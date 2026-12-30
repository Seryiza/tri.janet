(import sqlite3 :as sql)
(import ./codec)
(import ./store)

(defn- new-id [] (codec/uuid (codec/uuid-bytes (math/floor (* 1000 (os/clock))))))

(defn- definition [spec]
  (assert (and (dictionary? spec) (all |(index-of $ [:type :many :index]) (keys spec)))
          "invalid schema definition")
  (def kind (get spec :type :any))
  (def many (get spec :many false))
  (def indexed (get spec :index true))
  (assert (boolean? indexed) "expected a boolean :index")
  (assert (and (boolean? many)
               (index-of kind [:any :ref :keyword :string :number :boolean :symbol :tuple :struct]))
          "invalid schema type or cardinality")
  (if indexed {:type kind :many many} {:type kind :many many :index false}))

(defn- attribute [a]
  (assert (and (keyword? a) (not= a :db/schema) (not= a :db/id)) "invalid attribute")
  a)

# Keep 1 for intact snapshots. Decrement on every loss, even on a partial snapshot.
(defn- erase [conn condition args]
  (def removed (sql/eval conn (string "DELETE FROM facts WHERE " condition " RETURNING added,revoked") args))
  (unless (empty? removed)
    (sql/eval-many conn
      "UPDATE tx SET complete=complete-1 WHERE id>=?1 AND id<coalesce(?2,9223372036854775807)"
      (map |[($ :added) ($ :revoked)] removed))
    true))

(def- purge-arity {:db.history.purge/before 2 :db.history/purge 3 :db/purge 4
                   :db.purge/attribute 3 :db.purge/entity 2})

(defn- purge [view changes [op e a v]]
  (def conn (view :conn))
  (when (= op :db.history.purge/before)
    (def cutoff ((store/as-of conn :at-ms e) :tx))
    (break (erase conn "revoked<=? AND a<>'db/schema'" [cutoff])))
  (assert (codec/uuid? e) "purge requires a permanent entity id")
  (unless (= op :db.purge/entity) (attribute a))
  (def id (codec/encode e))
  (def attr (string a))
  (when (= op :db.history/purge)
    (var erased (erase conn "e=? AND a=? AND revoked IS NOT NULL" [id attr]))
    (when-let [[old xs] (changes [e a])]
      (each x (keys old)
        (unless (xs x)
          (erase conn "e=? AND a=? AND v=? AND revoked IS NULL" [id attr (codec/encode x)])
          (put old x nil)
          (set erased true))))
    (break erased))
  (eachp [[subject key] pair] changes
    (when (and (= e subject) (or (= op :db.purge/entity) (= a key)))
      (each xs pair (if (= op :db/purge) (put xs v nil) (table/clear xs)))))
  (case op
    :db/purge (erase conn "e=? AND a=? AND v=?" [id attr (codec/encode v)])
    :db.purge/attribute (erase conn "e=? AND a=?" [id attr])
    # Seek to each distinct attribute in the primary key instead of scanning every fact.
    :db.purge/entity
    (erase conn `e=? AND a IN (
      WITH RECURSIVE attrs(a) AS (
        SELECT min(a) FROM facts UNION ALL
        SELECT (SELECT min(a) FROM facts WHERE a>attrs.a) FROM attrs WHERE a IS NOT NULL)
      SELECT a FROM attrs)` [id])))

(defn- stage [view ops]
  (assert (indexed? ops) "expected transaction operations")
  (def tempids @{})
  (def changes @{})
  (def schemas @{})
  (var erased false)
  (defn entity [e]
    (if (symbol? e)
      (or (tempids e) (do (put tempids e (new-id)) (tempids e)))
      (do (assert (codec/uuid? e) "expected UUIDv7 or temporary symbol") e)))
  (defn spec [a]
    (unless (schemas a)
      (put schemas a (or (first (store/lookup view a :db/schema)) {})))
    (schemas a))
  (defn touch [e a &opt prior]
    (def key [e a])
    (unless (changes key)
      (def old (cond prior (get (prior) a @{})
                     (zero? (view :tx)) @{}
                     (frequencies (store/lookup view e a))))
      (put changes key [old (table/clone old)]))
    ((changes key) 1))
  (defn change [op id a value &opt prior]
    (def e (entity id))
    (def rule (spec (attribute a)))
    (def many (rule :many))
    (def xs (touch e a prior))
    (defn resolve [v]
      (assert (and (not (nil? v)) (not (and (number? v) (nan? v)))) "invalid fact value")
      (if (and (= :ref (rule :type)) (symbol? v)) (entity v) v))
    (case op
      :db/add (do (unless many (table/clear xs)) (put xs (resolve value) true))
      :db/retract (put xs (resolve value) nil)
      :db/set (do
                (assert (and many (indexed? value)) "db/set needs a many attribute and a collection")
                (table/clear xs)
                (each x value (put xs (resolve x) true)))
      (error (string "unknown operation " op))))
  (each item ops
    (def op (when (indexed? item) (first item)))
    (def arity (purge-arity op))
    (cond
      (dictionary? item)
      (let [id (if (has-key? item :db/id) (item :db/id) (new-id))]
        # An empty :many collection must not resolve a temporary ID.
        (def prior (when (and (pos? (view :tx)) (> (length item) 2))
                     (delay (store/lookup-many view (entity id)
                              (seq [a :keys item :when (and (keyword? a) (not= a :db/id))] a)))))
        (eachp [a v] item
          (unless (= a :db/id)
            (if (and ((spec (attribute a)) :many) (indexed? v))
              (each x v (change :db/add id a x prior))
              (change :db/add id a v prior)))))
      arity
      (do
        (assert (= (length item) arity) "invalid purge operation")
        (when (purge view changes item) (set erased true)))
      (= :db/schema op)
      (do
        (assert (= 3 (length item)) "expected [:db/schema attr spec]")
        (def [_ a raw] item)
        (def xs (touch (attribute a) :db/schema))
        (def schema (definition raw))
        (put schemas a schema)
        (table/clear xs)
        (put xs schema true))
      (do
        (assert (and (indexed? item) (= 4 (length item))) "invalid transaction operation")
        (change ;item))))
  (def unresolved (invert tempids))
  (def delta @[])
  (eachp [[e a] [old xs]] changes
    (unless (empty? xs) (put unresolved e nil))
    (unless (get (schemas a) :many)
      (assertf (<= (length xs) 1) "multiple values for %v" a))
    (eachk v old (unless (xs v) (array/push delta [false e a v])))
    (eachk v xs (unless (old v) (array/push delta [true e a v]))))
  (unless (empty? unresolved)
    (each [add? _ _ v] delta
      (when (and add? (unresolved v))
        (error (string "undeclared temporary id " (unresolved v)))))
    (each id (values unresolved) (put tempids id nil)))
  [delta (table/to-struct tempids) schemas erased])

(defn- validate [view delta schemas]
  (defn check [a v]
    (def kind (get (schemas a) :type :any))
    (assertf (or (= kind :any) (= (type v) kind) (and (= kind :ref) (codec/uuid? v)))
             "invalid value for %v, expected %v" a kind))
  (each [add? e a v] delta
    (when add?
      (if (= a :db/schema)
        # A schema change must also cover untouched entities in the final state.
        (when (pos? (view :tx))
          (def seen @{})
          (each [id x] (store/facts view e nil nil)
            (check e x)
            (unless (v :many)
              (assertf (not (seen id)) "multiple values for %v" e)
              (put seen id true))))
        (check a v)))))

(defn- write-batch [conn stmt rows]
  (when (empty? rows) (break))
  # total_changes() includes trigger side effects, so verify those writes directly.
  (if (or (= 1 (length rows))
          (first (sql/eval conn
            `SELECT 1 FROM sqlite_schema WHERE type='trigger' AND tbl_name='facts' COLLATE NOCASE
             UNION ALL
             SELECT 1 FROM sqlite_temp_schema WHERE type='trigger' AND tbl_name='facts' COLLATE NOCASE
             LIMIT 1`)))
    (let [checked (string stmt " RETURNING 1")]
      (each params rows
        (assert (= 1 (length (sql/eval conn checked params))) "unexpected fact count")))
    (do
      (defn count-changes [] ((first (sql/eval conn "SELECT total_changes() AS n")) :n))
      (def before (count-changes))
      (sql/eval-many conn stmt rows)
      (assert (= (length rows) (- (count-changes) before)) "unexpected fact count"))))

(defn- write-facts [conn tx delta schemas]
  (def encoded @{})
  (defn encode [x]
    (or (encoded x)
        (let [value (codec/encode x)]
          (when (codec/uuid? x) (put encoded x value))
          value)))
  (def adds @[])
  (def revokes @[])
  (each [add? e a v] delta
    (def id (encode e))
    (def value (encode v))
    (if add?
      (do
        (when (and (= a :db/schema) (> tx 1))
          (sql/eval conn "UPDATE facts SET indexed=?1 WHERE a=?2 AND indexed<>?1"
                    [(get v :index true) (string e)]))
        (array/push adds [tx id (string a) value (get (schemas a) :index true)]))
      (array/push revokes [tx id (string a) value])))
  (write-batch conn "UPDATE facts SET revoked=?,slot=added WHERE e=? AND a=? AND v=? AND slot=0" revokes)
  (write-batch conn "INSERT INTO facts(added,e,a,v,indexed) VALUES (?,?,?,?,?)" adds))

(defn- commit-changes [view ops]
  (def conn (view :conn))
  (def [delta tempids schemas erased] (stage view ops))
  (if (and (empty? delta) (not erased))
    {:tx (view :tx) :at-ms (view :at-ms) :changed? false :tempids tempids}
    (do
      (def at (max (view :at-ms) (math/floor (* 1000 (os/clock)))))
      (def uuid (codec/uuid-bytes at))
      (def tx (inc (view :tx)))
      (sql/eval conn "INSERT INTO tx(id,uuid,at_ms) VALUES (?,?,?)" [tx uuid at])
      (write-facts conn tx delta schemas)
      (validate view delta schemas)
      {:tx tx :tx-id (codec/uuid uuid) :at-ms at :changed? true :tempids tempids})))

(defn transact [conn input]
  (sql/eval conn "BEGIN IMMEDIATE")
  (try
    (do
      (def base (store/db conn))
      (def ops (if (function? input) (input base) input))
      (def result (commit-changes (merge base {:current? true}) ops))
      (sql/eval conn "COMMIT")
      result)
    ([err] (protect (sql/eval conn "ROLLBACK")) (error err))))
