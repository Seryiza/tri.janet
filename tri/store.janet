(import sqlite3 :as sql)
(import ./codec)

(def- ddl `
CREATE TABLE tx (
  id INTEGER PRIMARY KEY, uuid BLOB UNIQUE NOT NULL CHECK(length(uuid)=16),
  at_ms INTEGER NOT NULL, complete INTEGER NOT NULL DEFAULT 1
) STRICT;
CREATE INDEX tx_time ON tx(at_ms);
CREATE TABLE facts (
  e ANY NOT NULL, a TEXT NOT NULL, v ANY NOT NULL,
  added INTEGER NOT NULL REFERENCES tx(id),
  revoked INTEGER REFERENCES tx(id) CHECK (revoked > added),
  -- All live versions of the same fact compete for slot zero.
  slot INTEGER NOT NULL DEFAULT 0 CHECK(slot=CASE WHEN revoked IS NULL THEN 0 ELSE added END),
  indexed INTEGER NOT NULL DEFAULT 1 CHECK(indexed IN (0,1)),
  PRIMARY KEY(a,e,slot,v)
) STRICT, WITHOUT ROWID;
CREATE INDEX ave ON facts(a,v,slot,e) WHERE indexed=1;
PRAGMA application_id=0x4a444202;`)

(defn open [path]
  (def conn (sql/open path))
  (try
    (do
      (sql/eval conn "PRAGMA busy_timeout=5000; PRAGMA foreign_keys=ON; BEGIN IMMEDIATE")
      (def id ((first (sql/eval conn "PRAGMA application_id")) :application_id))
      (unless (= id 0x4a444202)
        (assert (and (zero? id) (empty? (sql/eval conn "SELECT 1 FROM sqlite_schema LIMIT 1")))
                "unexpected database format")
        (sql/eval conn ddl))
      (sql/eval conn "COMMIT; PRAGMA journal_mode=WAL; PRAGMA synchronous=FULL")
      conn)
    ([err] (sql/close conn) (error err))))

(def close sql/close)

(defn- snapshot [conn row]
  {:conn conn :tx (get row :id 0) :at-ms (get row :at_ms 0)
   :tx-id (when row (codec/uuid (row :uuid)))
   :complete? (= 1 (get row :complete 1))
   :revision (- 1 (get row :complete 1))})

(defn db [conn]
  (snapshot conn (first (sql/eval conn "SELECT * FROM tx ORDER BY id DESC LIMIT 1"))))

(defn as-of [source by point]
  (assert (and (number? point) (<= 0 point 9007199254740991) (= point (math/floor point)))
          "expected a nonnegative transaction number or Unix milliseconds")
  (def base (if (struct? source) source (db source)))
  (def conn (base :conn))
  (def stmt
    (case by
      :tx "SELECT * FROM tx WHERE id<=min(?1,?2) ORDER BY id DESC LIMIT 1"
      :at-ms "SELECT * FROM tx WHERE id<=?1 AND at_ms<=?2 ORDER BY at_ms DESC,id DESC LIMIT 1"
      (error "use :tx or :at-ms")))
  (snapshot conn (first (sql/eval conn stmt [(base :tx) point]))))

# Pin one SQLite snapshot even when a query calls Janet and reads several times.
(defn read-view [source f]
  (def conn (if (struct? source) (source :conn) source))
  (sql/eval conn "SAVEPOINT reading")
  (defer (sql/eval conn "RELEASE reading")
    (def head (db conn))
    (def view (if (struct? source) source head))
    (def current? (= (view :tx) (head :tx)))
    (when (and (not current?)
               (not= (view :revision) ((as-of head :tx (view :tx)) :revision)))
      (error "snapshot invalidated by history purge, call as-of again"))
    (f (merge view {:current? current?}))))

(defn- params [xs] (string (string/repeat "?," (dec (length xs))) "?"))

# Seek to each distinct attribute in the primary key instead of scanning every fact.
(def attribute-sql
  `WITH RECURSIVE attrs(a) AS (
     SELECT min(a) FROM facts UNION ALL
     SELECT (SELECT min(a) FROM facts WHERE a>attrs.a) FROM attrs WHERE a IS NOT NULL)
   SELECT a FROM attrs WHERE a IS NOT NULL`)

(defn- visibility [view args]
  (if (view :current?)
    "slot=0"
    (do
      (array/push args (view :tx) (view :tx) (view :tx))
      "slot<=? AND (revoked>? OR (slot=0 AND added<=?))")))

(defn attributes [view]
  (def args @[])
  (def stmt (string attribute-sql " AND a<>'db/schema' AND EXISTS"
                    " (SELECT 1 FROM facts WHERE facts.a=attrs.a AND " (visibility view args) ")"))
  (seq [row :in (sql/eval (view :conn) stmt args)] (keyword (row :a))))

(defn- rows [view attrs ids vs &opt by-value?]
  (def args (map string attrs))
  # SQLite otherwise scans the attribute for historical IN queries.
  (def pin? (and by-value? (not (view :current?)) (> (length vs) 1)))
  (var stmt (string (if (and vs (= 1 (length vs))) "SELECT e" "SELECT e,a,v")
                    " FROM facts" (if pin? " INDEXED BY ave" "")
                    " WHERE a IN (" (params attrs) ")"))
  (when ids
    (each id ids (array/push args (codec/encode id)))
    (set stmt (string stmt " AND e IN (" (params ids) ")")))
  (when vs
    (each v vs (array/push args (codec/encode v)))
    (set stmt (string stmt " AND v IN (" (params vs) ")" (if by-value? " AND indexed=1" ""))))
  (sql/eval (view :conn) (string stmt " AND " (visibility view args)) args))

(defn- value-index? [view attr]
  # Index membership follows the current schema even for historical queries.
  (def spec (first (rows {:conn (view :conn) :current? true} [:db/schema] [attr] nil)))
  (not (and spec (false? ((codec/decode (spec :v)) :index)))))

(defn facts [view attr e v]
  (assert (keyword? attr) "expected a keyword attribute")
  (def by-value? (and (nil? e) (not (nil? v)) (value-index? view attr)))
  (seq [row :in (rows view [attr] (unless (nil? e) [e]) (unless (nil? v) [v]) by-value?)]
    [(if (nil? e) (codec/decode (row :e)) e) (if (nil? v) (codec/decode (row :v)) v)]))

# Reserve three snapshot parameters and an optional value under SQLite's limit of 999.
(def- batch-limit 995)
(defn visible-ids [view ids]
  (seq [chunk :in (partition batch-limit ids)
        :let [args (map codec/encode chunk)
              stmt (string "SELECT column1 AS e FROM (VALUES " (string/repeat "(?)," (dec (length chunk)))
                           "(?)) AS ids WHERE EXISTS (SELECT 1 FROM facts WHERE e=ids.column1"
                           " AND a IN (" attribute-sql ") AND " (visibility view args) ")")]
        row :in (sql/eval (view :conn) stmt args)]
    (codec/decode (row :e))))

(defn each-row [view ids attrs visit &opt value]
  (def vs (unless (nil? value) [value]))
  (loop [fields :in (partition (div batch-limit 2) attrs)
         chunk :in (if ids (partition (- batch-limit (length fields)) ids) [nil])
         row :in (rows view fields chunk vs)]
    (visit row)))

# With a, v and slot fixed, the primary key gives one match per entity.
(defn each-match [view [attr value] attrs visit]
  (def lookup (string " WHERE m.a=? AND m.v=? AND m.slot=0"
                      (if (value-index? view attr) " AND m.indexed=1" "")))
  (def args [(string attr) (codec/encode value)])
  (each fields (if (empty? attrs) [[]] (partition batch-limit attrs))
    (def stmt (if (empty? fields)
                "SELECT m.e FROM facts m"
                (string "SELECT m.e,f.a,f.v FROM facts m LEFT JOIN facts f"
                        " ON f.e=m.e AND f.slot=0 AND f.a IN (" (params fields) ")")))
    (each row (sql/eval (view :conn) (string stmt lookup) (array/concat (map string fields) args))
      (visit row))))

(defn- batch [view ids attrs triples? &opt value]
  (def out @[])
  (each-row view ids attrs
    (fn [row]
      (def e (codec/decode (row :e)))
      (def v (if (nil? value) (codec/decode (row :v)) value))
      (array/push out (if triples? [e (keyword (row :a)) v] [e v])))
    value)
  out)

(defn schemas [view attrs]
  (tabseq [[a _ spec] :in (batch view attrs [:db/schema] true)] a spec))

(defn- dense? [view attr n]
  # For multi-batch joins, a smaller attribute is cheaper to read once.
  (and (>= n batch-limit)
       (empty? (sql/eval (view :conn) "SELECT 1 FROM facts WHERE a=? LIMIT 1 OFFSET ?"
                         [(string attr) n]))))

(defn candidates [view attr ids value]
  (if (dense? view attr (length ids))
    (facts view attr nil value)
    (batch view ids [attr] false value)))

(defn reverse-facts [view attr vs]
  (def by-value? (value-index? view attr))
  # shortcut: cap unindexed scans at three passes, revisit for multi-KiB values.
  (if (or (and (not by-value?) (> (length vs) (* 3 batch-limit)))
          (dense? view attr (length vs)))
    (facts view attr nil nil)
    (seq [chunk :in (partition batch-limit vs)
          row :in (rows view [attr] nil chunk by-value?)]
      [(codec/decode (row :e))
       (if (= 1 (length chunk)) (first chunk) (codec/decode (row :v)))])))

(defn scan [source ids attrs]
  (assert (and (indexed? attrs) (all keyword? attrs)) "expected keyword attributes")
  (when (not (nil? ids))
    (assert (indexed? ids) "expected entity ids")
    (def schema? (index-of :db/schema attrs))
    (def data? (some |(not= :db/schema $) attrs))
    (each id ids
      (assert (if (keyword? id) (or schema? (empty? attrs))
                (and (codec/uuid? id) (or data? (empty? attrs))))
              "invalid entity id")))
  (read-view source |(batch $ (when ids (distinct ids)) (distinct attrs) true)))

(defn lookup-many [view e attrs]
  (def old @{})
  (loop [fields :in (partition batch-limit attrs)
         row :in (rows view fields [e] nil)]
    (def a (keyword (row :a)))
    (unless (old a) (put old a @{}))
    (put (old a) (codec/decode (row :v)) true))
  old)

# A single-valued attribute can have at most one visible version. Check the live
# slot first, then search backwards through additions up to the snapshot.
(def- historical-one
  `SELECT v FROM facts WHERE a=?1 AND e=?2 AND slot=0 AND added<=?3
   UNION ALL SELECT v FROM (
     SELECT v FROM facts WHERE a=?1 AND e=?2 AND slot>0 AND slot<=?3 AND revoked>?3
     ORDER BY slot DESC LIMIT 1)
   LIMIT 1`)

(defn lookup [view e a]
  (assert (if (= a :db/schema) (keyword? e) (codec/uuid? e)) "invalid entity id")
  (assert (keyword? a) "expected a keyword attribute")
  (if (or (view :current?) (and (not= a :db/schema) (get (first (lookup view a :db/schema)) :many)))
    (map |($ 1) (facts view a e nil))
    (seq [row :in (sql/eval (view :conn) historical-one [(string a) (codec/encode e) (view :tx)])]
      (codec/decode (row :v)))))

(defn read-values [source e a]
  (read-view source |(lookup $ e a)))

(defn value [source e a]
  (def xs (read-values source e a))
  (assert (<= (length xs) 1) "expected at most one value")
  (first xs))
