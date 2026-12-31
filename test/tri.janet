(import ../tri :as d)
(import ../tri/codec)
(import ../tri/store)
(import sqlite3 :as sql)

(defn- rejects [f &opt message]
  (def [ok result] (protect (f)))
  (assert (not ok) "expected failure")
  (when message (assertf (= message result) "unexpected error: %v" result)))

(defn- position [db]
  (d/q db '[:find ?p . :where [?v :video/position ?p]]))

(defn- persistence [path]
  (def first-tx
    (with [conn (d/open path)]
      (def t (d/transact conn '[{:db/id video :video/title "Janet" :video/position 60}]))
      (def id ((t :tempids) 'video))
      (def previous (d/db conn))
      (assert (= 1 (t :tx)))
      (assert (nil? (position (d/as-of conn :tx 0))))
      (assert (nil? (position (d/as-of conn :at-ms (dec (t :at-ms))))))
      (assert (not ((d/transact conn [[:db/add id :video/position 60]]) :changed?)))
      (rejects |(d/transact conn [[:db/add id :video/position 90] [:db/add id :bad nil]]))
      (assert (= 60 (position conn)))
      (def next-tx
        (d/transact conn
          (fn [db]
            (assert (= 60 (d/value db id :video/position)))
            (assert (= {:video/position 60} (d/pull db [:video/position] id)))
            [[:db/add id :video/position 120]])))
      (assert (= 2 (next-tx :tx)))
      (assert (= 120 (position conn)))
      (assert (= 60 (position previous)))
      (assert (= 60 (position (d/as-of previous :tx 2))))
      (assert (= 60 (position (d/as-of previous :at-ms (t :at-ms)))))
      (assert (<= (t :at-ms) (next-tx :at-ms)))
      (assert (= (if (= (t :at-ms) (next-tx :at-ms)) 120 60)
                 (position (d/as-of conn :at-ms (t :at-ms)))))
      t))
  (with [conn (d/open path)]
    (def id ((first-tx :tempids) 'video))
    (assert (= (first-tx :tx-id) ((d/as-of conn :tx 1) :tx-id)))
    (assert (= 120 (position conn)))
    (assert (= 60 (position (d/as-of conn :tx (first-tx :tx)))))
    (assert (= {:video/position 60} (d/pull (d/as-of conn :tx 1) [:video/position] id)))
    (assert (nil? (d/pull (d/as-of conn :at-ms (dec (first-tx :at-ms))) [:db/id] id)))
    (assert (= {:video/position 120} (d/pull conn [:video/position] id)))
    (assert (= "Janet" (d/value conn id :video/title)))
    (assert (= "ok" ((first (sql/eval conn "PRAGMA integrity_check")) :integrity_check)))))

(defn- concurrent [path]
  (with [reader (d/open path)]
    (with [writer (d/open path)]
      (def video (d/q reader '[:find ?v . :where [?v :video/title "Janet"]]))
      (def old (d/db reader))
      (defn update-between-clauses [_]
        (d/transact writer [[:db/add video :video/position 180]])
        true)
      (assert (= 120 (d/q reader '[:find ?p .
                                  :where [?v :video/title "Janet"]
                                         [(update-between-clauses ?v)]
                                         [?v :video/position ?p]])))
      (assert (= 180 (position reader)))
      (assert (= 120 (position old)))
      (defn edit [db]
        (assert (= 120 (d/value db video :video/position)) "conflict")
        [[:db/add video :video/position 45]])
      (rejects |(d/transact reader edit))
      (assert (= 180 (position writer)))
      (sql/eval writer "PRAGMA busy_timeout=1")
      (d/transact reader
        (fn [_]
          (rejects |(d/transact writer [[:db/add video :video/position 99]]))
          [[:db/add video :note "saved"]]))
      (assert (= "saved" (d/value writer video :note)))
      (assert (= 180 (position reader)))
      (d/transact writer [[:db/schema :owner {:type :ref}]
                          {:db/id 'owner :name "before"} [:db/add video :owner 'owner]])
      (def owner (d/value reader video :owner))
      (defn change-child [_]
        (d/transact writer [[:db/add owner :name "after"] [:db/schema :name {:many true}]])
        true)
      (def pattern '[{:owner [:name]}])
      (assert (= {:owner {:name "before"}}
                 (d/q reader '[:find (pull ?v ?pattern) . :in ?pattern
                               :where [?v :video/title "Janet"] [(change-child ?v)]] pattern)))
      (assert (= {:owner {:name ["after"]}} (d/pull reader pattern video))))))

(defn- transactions []
  (with [c (d/open ":memory:")]
    (def t (d/transact c '[[:db/schema :tag {:many true :type :keyword}]
                           [:db/schema :rating {:type :string}]
                           [:db/schema :parent {:type :ref}]
                           {:db/id child :parent root :tag [:a :b] :rating "5"}
                           {:db/id root :title "Programming"}]))
    (def id ((t :tempids) 'child))
    (def root ((t :tempids) 'root))
    (def old (d/db c))
    (assert (and (codec/uuid? id) (codec/uuid? (t :tx-id)) (not= root id)))
    (assert (= root (d/value c id :parent)))
    (def ref (((sql/eval c "SELECT v FROM facts WHERE a='parent'") 0) :v))
    (assert (and (= 17 (length ref)) (= 1 (ref 0)) (= root (codec/uuid (string/slice ref 1)))))
    (defn unchanged [ops] (assert (false? ((d/transact c ops) :changed?))))
    (unchanged [[:db/schema :rating {:type :string :many false}]
                [:db/add id :rating "7"] [:db/add id :rating "5"]
                [:db/retract id :tag :absent]])
    (def canceled (d/transact c '[[:db/add tmp :tag :a] [:db/retract tmp :tag :a]]))
    (assert (and (empty? (canceled :tempids)) (false? (canceled :changed?))))
    (each target '[[:db/set missing :tag []] {:db/id missing :tag []}]
      (rejects |(d/transact c [[:db/add id :parent 'missing] target])))
    (rejects |(d/transact c '[{:parent missing} [:db/add missing :tag :a]
                              [:db/retract missing :tag :a]]))
    (rejects |(d/transact c '[{:parent missing} [:db/schema :parent {}]]))
    (assert (= 1 ((d/db c) :tx)))
    (each ops [[[:db/schema :tag {:type :keyword}]]
               [[:db/schema :rating {:type :number}]]
               [[:db/add id :title "must rollback"] [:db/add id :rating 0]]
               [[:db/add id :rating false]]
               [[:db/add id :parent 'typo]]
               [[:db/add id :parent "bad"]]
               [[:db/add id :value [@[]]]]
               [[:db/add id :value @{}]]
               [[:db/add id :value math/nan]]]
      (rejects |(d/transact c ops)))
    (assert (nil? (d/value c id :title)))
    (assert (= 1 ((d/db c) :tx)))
    (d/transact c [[:db/schema :rating {:type :number}]
                   {:db/id id :rating 5 :tag [:b :c]}])
    (assert (= 5 (d/value c id :rating)))
    (assert (= "5" (d/value old id :rating)))
    (assert (= :string ((d/value old :rating :db/schema) :type)))
    (assert (= :number ((d/value c :rating :db/schema) :type)))
    (assert (deep= @[:a :b :c] (sorted (d/values c id :tag))))
    (d/transact c [[:db/set id :tag [:a]] [:db/add id :tag :b]])
    (assert (deep= @[:a :b] (sorted (d/values c id :tag))))
    (d/transact c [[:db/set id :tag []]])
    (assert (empty? (d/values c id :tag)))
    (assert (= 2 (length (d/values old id :tag))))
    (def data {:point [1.25 -2.5] :enabled false :text "snowman ☃\0!"})
    (d/transact c [{:db/id id :data data :enabled false}])
    (assert (= data (d/value c id :data)))
    (assert (false? (d/value c id :enabled)))
    (d/transact c [{:db/id id :n (- 0.0) :coords '[1 2]}])
    (assert (= id (d/q c '[:find ?id . :where [?id :n 0]])))
    (assert (= '[1 2] (d/value c id :coords)))
    (assert (= id (d/q c '[:find ?id . :where [?id :coords [1 2]]])))
    (assert (nil? (d/q c '[:find ?id . :where [?id :coords (1 2)]])))
    (unchanged [[:db/add id :coords '[1 2]]])
    (unchanged [[:db/add id :data data] [:db/add id :enabled false]])
    (d/transact c [[:db/retract id :enabled false]])
    (assert (nil? (d/value c id :enabled)))))

(defn- companies [db prefix]
  (defn wanted? [domain] (string/has-prefix? prefix domain))
  (d/q db '[:find ?person ?company
            :where [?person :person/domain ?raw]
                   [(string/ascii-lower ?raw) ?domain]
                   [(wanted? ?domain)]
                   [?company :company/domain ?domain]]))

(defn- queries []
  (with [c (d/open ":memory:")]
    (def ids ((d/transact c '[{:db/id a :name "Alice" :person/domain "Example.org"}
                              {:db/id b :name "Alice" :person/domain "None"}
                              {:db/id org :company/domain "example.org"}
                              {:db/id o2 :company/domain "example.org"}]) :tempids))
    (def a (ids 'a))
    (assert (deep= (sorted (companies c "ex")) (sorted [[a (ids 'org)] [a (ids 'o2)]])))
    (assert (empty? (companies c "other")))
    (assert (= "Alice" (d/q c '[:find ?name . :where [?id :name ?name]])))
    (do
      (def struct :shadow "test")
      (assert (= "test" (d/q c '[:find ?s . :in ?s :where [(string? ?s)]] struct))))
    (assert (deep= @["Alice"] (d/q c '[:find [?name ...] :where [?id :name ?name]])))
    (assert (= [a "Alice"] (d/q c '[:find [?id ?name] :in ?id :where [?id :name ?name]] a)))
    (assert (nil? (d/q c '[:find [?id] :where [?id :name "Bob"]])))
    (assert (nil? (d/q c '[:find ?id . :where [?id :name "Bob"]])))
    (rejects |(d/q c '[:find ?id . :where [?id :name "Alice"]]))
    (rejects |(d/q c '[:find [?id ?name] :where [?id :name ?name]]))
    (assert (false? (d/q c '[:find ?x . :where [?id :name ?name] [(empty? ?name) ?x]])))
    (assert (false? (d/q c '[:find ?x . :in ?x :where [(not ?x)]] false)))
    (assert (empty? (d/q c '[:find ?x :where [?id :name ?s] [(string/find "Z" ?s) ?x]])))
    (def saved '[:find ?n . :in ?id :where [?id :name ?s] [(size ?s) ?n]])
    (assert (= 5 (d/run c saved {'size length} a)))
    (rejects |(d/run c saved {} a) "unknown function size")
    (rejects |(d/run c saved {'size length}))
    (def lower string/ascii-lower)
    (def fns {'lower lower})
    (def invalid '[[(norm ?e ?y) [?e :name ?s] [(lower ?s) ?y]]])
    (def message "function lower is not allowed in rules")
    (rejects |(d/run c '[:find ?y :in % :where (norm ?e ?y)] fns invalid) message)
    (rejects |(d/q c '[:find ?y :in % :where (norm ?e ?y)] invalid) message)
    (def names '[[(named ?e ?s) [?e :name ?s]]])
    (def normalize '[:find ?y . :in % :where (named ?e ?s) [(lower ?s) ?y]])
    (assert (= "alice" (d/run c normalize fns names)))
    (assert (= "alice" (d/q c '[:find ?y . :in % :where (named ?e ?s) [(lower ?s) ?y]] names)))
    (rejects |(d/q c '[:find ?x :where [?id :name ?s] [(length ?typo) ?x]]))
    (rejects |(d/q c '[:find ?typo :where [?id :name "absent"]]))
    (rejects |(d/q c '[:find ?x :where [?x :name ?s] [(error "fail")]]))
    (d/transact c [[:db/add a :self a]])
    (assert (= a (d/q c '[:find ?x . :where [?x :self ?x]])))
    (def before (d/db c))
    (d/transact c (seq [i :range [0 40]] {:n i :person/domain "EXAMPLE.org"}))
    (assert (= 82 (length (companies c "ex"))))
    (assert (= 2 (length (companies before "ex"))))))

(defn- fact-keys []
  (with [c (d/open ":memory:")]
    (def bad-attr (keyword "invalid attribute"))
    (rejects |(d/transact c [{bad-attr "first"}]))
    (assert (zero? ((d/db c) :tx)))
    (def data [false 0 "text" [1 2] {:x [false 0]}])
    (defn item [i] {:title (string i) :data (data (mod i (length data)))})
    (defn check [view n]
      (def message "expected an immutable Janet value")
      (rejects |(d/run view [:find '?e :where ['?s :title '?t] ['?e bad-attr '?t]] {}))
      (defn bad-key [s x] (if (= s "31") @[] x))
      (rejects |(d/q view '[:find ?id :where [?id :title ?s]
                             [(string/split ":" ?s) ?xs] [?id :title ?xs]]) message)
      (rejects |(d/q view '[:find ?id :in ?k :where [?id :title ?s] [?k :title ?s]] @[]) message)
      (rejects |(d/q view '[:find ?id :in ?k :where [?id :title ?s] [?id :data ?k]] [@[]]) message)
      (rejects |(d/q view '[:find ?id :where [?id :title ?s]
                             [(bad-key ?s ?id) ?k] [?k :title ?s]]) message)
      (rejects |(d/q view '[:find ?id :where [?id :title ?s]
                             [(bad-key ?s ?s) ?k] [?id :title ?k]]) message)
      (var calls 0)
      (defn bad-second [id] (if (= 2 (++ calls)) @[] id))
      (rejects |(d/q view '[:find ?id :in ?v :where [?id :title ?s]
                             [(bad-second ?id) ?k] [?k :title ?v]] (symbol "nil"))
               "invalid symbol")
      (assert (= n (length (d/q view '[:find ?id :where [?id :title ?s]
                                       [(string/split ":" ?s) ?xs] [(first ?xs) ?t]
                                       [?id :title ?t]]))))
      (each x data
        (def expected (seq [i :range [0 n] :when (= x ((item i) :data))] (string i)))
        (def found (d/q view '[:find [?s ...] :in ?x :where [?id :title ?s] [?id :data ?x]] x))
        (assert (deep= (sorted expected) (sorted found)))))
    (d/transact c (seq [i :range [0 32]] (item i)))
    (each n [32 33]
      (def snapshot (d/db c))
      (check c n)
      (d/transact c [(item n)])
      (check snapshot n))))

(defn- rules-test []
  (with [c (d/open ":memory:")]
    (each invalid '[[[(r ?x) (r ?x ?y)]] [[(r ?x) (r ?y)]]]
      (rejects |(d/q c '[:find ?x :in % :where (r ?x)] invalid)))
    (def ids ((d/transact c '[[:db/schema :parent {:type :ref}]
                              {:db/id a :name "root"}
                              {:db/id b :parent a :name "mid" :tag :study}
                              {:db/id c :parent b :name "leaf" :inherits true}]) :tempids))
    (def rules '[[(under ?child ?root) [?child :parent ?root]]
                 [(under ?child ?root) (under ?parent ?root) [?child :parent ?parent]]
                 [(tagged ?n ?t) [?n :tag ?t]]
                 [(tagged ?n ?t) [?n :parent ?p] [?n :inherits true] (tagged ?p ?t)]])
    (defn under [db]
      (sorted (d/q db '[:find [?name ...] :in % ?root
                        :where (under ?x ?root) [?x :name ?name]] rules (ids 'a))))
    (defn below [db root]
      (def fixed ~[[(below ?x) [?x :parent ,root]]
                   [(below ?x) (below ?p) [?x :parent ?p]]])
      (sorted (d/q db '[:find [?name ...] :in % :where (below ?x) [?x :name ?name]] fixed)))
    (def old (d/db c))
    (assert (deep= @["leaf" "mid"] (under old)))
    (assert (empty? (below old (ids 'c))))
    (assert (= 2 (length (d/q c '[:find ?node :in % :where (tagged ?node :study)] rules))))
    (d/transact c [[:db/add (ids 'a) :parent (ids 'c)]])
    (assert (deep= @["leaf" "mid" "root"] (under c)))
    (assert (deep= (under c) (below c (ids 'a))))
    (assert (deep= @["leaf" "mid"] (under old)))
    (d/transact c [[:db/retract (ids 'c) :parent (ids 'b)]])
    (assert (deep= @["mid"] (under c)))
    (d/transact c (seq [i :range [0 33]] {:parent (ids 'c) :name (string i)}))
    (def split (d/db c))
    (d/transact c [[:db/add (ids 'c) :parent (ids 'b)]])
    (assert (= 36 (length (under c))))
    (assert (deep= (under c) (below c (ids 'a))))
    (assert (deep= @["mid"] (under split)))
    (assert (deep= (under split) (below split (ids 'a))))))

(defn- purges []
  (with [c (d/open ":memory:")]
    (def t (d/transact c '[{:db/id p :end 60 :note "A"}]))
    (def id ((t :tempids) 'p))
    (def original (d/db c))
    (d/transact c [[:db/add id :end 120] [:db.history.purge/before 9007199254740991]])
    (assert (= 60 (d/value original id :end)))
    (d/transact c [[:db/add id :note "B"]])
    (def fourth (d/transact c [[:db/add id :end 60]]))
    (defn at [n] (d/as-of c :tx n))
    (rejects |(d/transact c [[:db.history/purge id :end] [:db/add id :note @{}]]))
    (assert (= 120 (d/value (at 2) id :end)))
    (assert ((at 2) :complete?))
    (d/transact c [[:db.history/purge id :end]])
    (each i [1 2 3]
      (assert (false? ((at i) :complete?)))
      (assert (nil? (d/value (at i) id :end))))
    (rejects |(d/value original id :end))
    (assert (= "A" (d/value (at 2) id :note)))
    (assert (= "B" (d/value (at 3) id :note)))
    (assert ((at 4) :complete?))
    (assert (= 60 (d/value (at 4) id :end)))
    (assert (false? ((d/transact c [[:db.history/purge id :end]]) :changed?)))
    (def partial-view (at 2))
    (assert (= "A" (d/value partial-view id :note)))
    (d/transact c [[:db.history.purge/before (fourth :at-ms)]])
    (rejects |(d/value partial-view id :note))
    (assert (nil? (d/value (at 2) id :note)))
    (assert (= "B" (d/value c id :note)))
    (d/transact c [[:db/add id :end 180] [:db.history/purge id :end]])
    (assert (= 180 (d/value c id :end)))
    (assert (nil? (d/value (at 4) id :end)))
    (def first-180 (d/db c))
    (d/transact c [[:db/add id :end 240]])
    (def other (d/db c))
    (d/transact c [[:db/add id :end 180]])
    (d/transact c [[:db/purge id :end 180]])
    (assert (nil? (d/value c id :end)))
    (assert (nil? (d/value (at (first-180 :tx)) id :end)))
    (assert (= 240 (d/value other id :end)))
    (d/transact c [[:db/add id :end 240]])
    (d/transact c [[:db.purge/attribute id :end]])
    (assert (nil? (d/value c id :end)))
    (assert (nil? (d/value (at (other :tx)) id :end)))
    (assert (= "B" (d/value c id :note)))
    (d/transact c [[:db.purge/entity id]])
    (assert (nil? (d/value (at 4) id :note)))
    (assert (empty? (d/q c '[:find ?n :where [?e :note ?n]])))))

(defn- late-edit []
  (with [c (d/open ":memory:")]
    (def ids ((d/transact c '[[:db/schema :pass {:type :ref}]
                              {:db/id p :event-ms 100 :end 60 :note "A"}
                              {:db/id link :pass p}]) :tempids))
    (def id (ids 'p))
    (d/transact c [{:db/id id :note "B"}])
    (d/transact c [{:db/id id :event-ms 50 :end 120}])
    (sql/eval c "UPDATE tx SET at_ms=2000")
    (assert (= 3 ((d/as-of c :at-ms 2000) :tx)))
    (assert (= 2 ((d/as-of (d/as-of c :tx 2) :at-ms 2000) :tx)))
    (sql/eval c "UPDATE tx SET at_ms=id*1000")
    (defn read-pass [db]
      (d/q db '[:find [?time ?end ?note] :in ?p
                :where [?p :event-ms ?time] [?p :end ?end] [?p :note ?note]] id))
    (def before (d/as-of c :at-ms 2000))
    (d/transact c [[:db.history.purge/before 2000]])
    (assert (false? ((d/as-of c :tx 1) :complete?)))
    (assert (= [100 60 "B"] (read-pass before)))
    (assert (= {:end 60} (d/pull before [:end] id)))
    (assert (= {:end 120} (d/pull (d/as-of c :at-ms 3000) [:end] id)))
    (assert (= [50 120 "B"] (read-pass c)))
    (d/transact c [[:db.purge/entity id]])
    (assert (= id (d/value c (ids 'link) :pass)))))

(defn- foreign-db [path]
  (with [c (sql/open path)]
    (sql/eval c "CREATE TABLE other (n INTEGER); INSERT INTO other VALUES (7)"))
  (rejects |(d/open path))
  (with [c (sql/open path)]
    (assert (= 7 ((first (sql/eval c "SELECT n FROM other")) :n)))
    (assert (= 1 (length (sql/eval c "SELECT * FROM sqlite_schema"))))
    (sql/eval c "PRAGMA application_id=0x4a444203"))
  (rejects |(d/open path)))

(defn- pull-queries []
  (with [c (d/open ":memory:")]
    (def ids ((d/transact c
                '[[:db/schema :part/next {:type :ref}]
                  [:db/schema :tag {:many true}]
                  {:db/id a :part/doc "D" :doc/text "first" :part/next b :tag [false 7] :flag false}
                  {:db/id b :part/doc "D" :doc/text "last"}
                  {:db/id z :part/doc "Z" :doc/text "last"}]) :tempids))
    (def a (ids 'a))
    (def b (ids 'b))
    (def pattern [:db/id :part/next [:doc/text :as :txt] [:flag :default "none"] :tag])
    (defn parts [db selector]
      (d/q db '[:find [(pull ?p ?pattern) ...] :in ?doc ?pattern
                :where [?p :part/doc ?doc]] "D" selector))
    (defn general [db selector]
      (d/q db '[:find [(pull ?p ?pattern) ...] :in ?doc ?pattern
                :where [?p :part/doc ?doc] [(identity ?p)]] "D" selector))
    (defn compare-paths [db]
      (each p [pattern [:db/id] [:missing] [:part/next] [:part/doc] [:tag]
               [[:missing :default false]] '[*] '[{:part/next [:doc/text]}]]
        (assert (deep= (sorted (parts db p)) (sorted (general db p))))))
    (compare-paths c)
    (def items (tabseq [m :in (parts c pattern)] (m :db/id) m))
    (assert (= 2 (length items)))
    (assert (= {:db/id b} ((items a) :part/next)))
    (assert (false? ((items a) :flag)))
    (assert (= {:db/id b :txt "last" :flag "none"} (items b)))
    (assert (deep= (sorted [false 7]) (sorted ((items a) :tag))))
    (assert (= (items a) (d/q c '[:find (pull ?p ?pattern) . :in ?pattern
                                   :where [?p :doc/text "first"]] pattern)))
    (assert (= [a (items a)] (d/q c '[:find [?p (pull ?p ?pattern)] :in ?pattern
                                      :where [?p :doc/text "first"]] pattern)))
    (assert (= [b nil] (first (d/q c '[:find ?p (pull ?p [:missing])
                                       :where [?p :part/doc "D"] [?p :doc/text "last"]]))))
    (assert (deep= @[nil nil] (d/q c '[:find [(pull ?p [:missing]) ...] :where [?p :part/doc "D"]])))
    (assert (= {:missing '(error "data")}
               (d/q c '[:find (pull ?p [[:missing :default (error "data")]]) .
                         :where [?p :doc/text "first"]])))
    (assert (deep= @[{:doc/text "first"}]
                   (d/q c '[:find [(pull ?p [:doc/text]) ...] :in ?p :where [?p :part/doc "D"]] a)))
    (assert (= 1 (length (d/q c '[:find [?p ...] :where [?p :part/doc "D"] [?p :part/next ?n]]))))
    (assert (= 1 (length (d/q c '[:find (pull ?p [:doc/text]) :where [?p :tag ?x]]))))
    (assert (= 2 (length (d/q c '[:find (pull ?p [:doc/text]) :where [?p :doc/text "last"]]))))
    (rejects |(d/q c '[:find (pull ?p [:doc/text]) . :where [?p :doc/text "last"]]))
    (rejects |(d/q c '[:find [(pull ?p [:missing])] :where [?p :part/doc "D"]]))
    (defn last-part? [s] (= s "last"))
    (def row [a {:doc/text "first"} {:doc/text "last"} 4])
    (assert (= row (d/q c '[:find [?a (pull ?a [:doc/text]) (pull ?b [:doc/text]) ?n]
                             :where [?a :part/next ?b] [?b :doc/text ?text]
                                    [(last-part? ?text)] [(length ?text) ?n]])))
    (def saved '[:find (pull ?p [:flag]) . :in % :where (tagged ?p ?x) [(accept ?x)]])
    (def rules '[[(tagged ?p ?x) [?p :tag ?x]]])
    (assert (= {:flag false} (d/run c saved {'accept number?} rules)))
    (rejects |(d/run c saved {} rules) "unknown function accept")
    (assert (= {:flag false} (first (d/q c '[:find [(pull ?p [:flag]) ...] :where [?p :flag false]]))))
    (assert (empty? (d/q c '[:find [(pull ?p [:doc/text]) ...] :where [?p :part/doc "absent"]])))
    (def old (d/db c))
    (d/transact c [[:db/schema :part/doc {:index false}] [:db/add b :part/doc "Z"]
                   [:db/add a :doc/text "new"] [:db/add a :tag 8]])
    (compare-paths c)
    (compare-paths old)
    (assert (deep= @[{:doc/text "new"}] (parts c [:doc/text])))
    (assert (= (items a) (d/pull old pattern a)))
    (assert (deep= (sorted (parts old pattern)) (sorted (parts (d/as-of c :tx 1) pattern))))
    (d/transact c (seq [i :range [10 1010]] [:db/add a :tag i]))
    (assert (= 1000 (length ((first (parts c [:tag])) :tag))))
    (assert (= 1003 (length ((d/pull c [[:tag :limit nil]] a) :tag))))
    (assert (= 5 (length ((d/pull c [[:tag :limit 5]] a) :tag))))))

(defn- pull-refs []
  (with [c (d/open ":memory:")]
    (def ids ((d/transact c
                '[[:db/schema :person/parent {:type :ref :index false}]
                  [:db/schema :friend {:type :ref :many true}]
                  {:db/id x :name "X" :friend [y z] :person/parent x}
                  {:db/id y :name "" :person/parent x :friend [x]}
                  {:db/id z :name "\x00\xff" :person/parent x}]) :tempids))
    (def x (ids 'x))
    (def y (ids 'y))
    (def z (ids 'z))
    (def missing (codec/uuid (codec/uuid-bytes 0)))
    (d/transact c [{:db/id y :raw x}])
    (def old (d/db c))
    (assert (= {:db/id y :name "" :friend [{:db/id x}] :person/parent {:db/id x} :raw x}
               (d/pull c '[*] y)))
    (assert (= {:db/id y "title" "" :friend [{:db/id x}] :person/parent {:name "X"} :raw x}
               (d/pull c '[[:name :as "title" :default "none"] * {:person/parent [:name]}] y)))
    (assert (= {:name "\x00\xff" :other false}
               (d/pull c [:name [:other :default false]] z)))
    (def nested '[{:friend [:name] :person/parent [{:person/parent [:name]}]}])
    (def item (d/pull c nested x))
    (assert (deep= (sorted [{:name ""} {:name "\x00\xff"}]) (sorted (item :friend))))
    (assert (= {:person/parent {:name "X"}} (item :person/parent)))
    (def back '[{[:person/_parent :limit nil :as :children] [:db/id :name]}])
    (assert (deep= (sorted [x y z]) (sorted (map |($ :db/id) ((d/pull c back x) :children)))))
    (assert (= {:_friend [{:db/id x}]} (d/pull c [:_friend] y)))
    (assert (nil? (d/pull c back z)))
    (assert (nil? (d/pull c [:db/id [:name :default false]] missing)))
    (assert (deep= @[{:name ""} {:name "X"} {:name ""}] (d/pull-many c [:name] [y missing x y])))
    (assert (deep= @[{:friend [{:name "X"}]}] (d/pull-many c '[{:friend [:name]}] [z y])))
    (d/transact c [[:db/schema :raw {:type :ref :many true}] [:db/add y :person/parent missing]
                   [:db/add y :title "new"]])
    (assert (= "" ((d/pull old '[* [:name :as :title]] y) :title)))
    (rejects |(d/pull c '[* [:name :as :title]] y) "duplicate pull output key")
    (assert (= {:raw [{:db/id x}]} (d/pull c [:raw] y)))
    (assert (= {:raw x} (d/pull old [:raw] y)))
    (assert (= {:person/parent {:db/id missing}} (d/pull c [:person/parent] y)))
    (assert (nil? (d/pull c '[{:person/parent [:db/id :name]}] y)))
    (assert (nil? (d/pull c '[{[:person/parent :default false] [:name]}] y)))
    (assert (nil? (d/pull c back missing)))
    (assert (= 2 (length ((d/pull c back x) :children))))
    (assert (= 3 (length ((d/pull old back x) :children))))
    (d/transact c [[:db.purge/entity x]])
    (rejects |(d/pull old [:db/id] x))
    (rejects |(d/pull-many old [:db/id] []))
    (rejects |(d/q old '[:find [(pull ?p [:name]) ...] :where [?p :name "X"]]))
    (assert (nil? (d/pull c '[*] x)))))

(defn- pull-errors []
  (with [c (d/open ":memory:")]
    (d/transact c '[[:db/schema :tag {:many true}] [:db/schema :parent {:type :ref}]])
    (defn fast [p]
      (d/q c '[:find [(pull ?e ?p) ...] :in ?p :where [?e :name "none"]] p))
    (defn general [p]
      (d/q c '[:find [(pull ?e ?p) ...] :in ?p :where [?e :name "none"] [(identity ?e)]] p))
    (each p [nil math/nan :name ["name"] [:db/schema] [:name :name] '[* *] '[* [:name :as :db/id]]
             [:name [:other :as :name]] [[:name :as :n :as :m]] [[:name :as false]]
             [[:tag :limit nil :limit 2]] [[:tag :limit 0]] [[:tag :limit 0.1]] [[:tag :limit -1]]
             [[:name :limit 1]] [[:tag :limit math/inf]] [[:tag :limit false]] [[:tag :limit]]
             [[:name :default nil]] [[:name :default @[]]] [[:name :xform :str]]
             [{:name [:db/id]}] [:_name] [{:parent 2}] '[{:parent ...}] '[{:parent [:x :x]}]
             '[{}] '[(limit :tag 1)] [(keyword "bad key")] [[:name :as (keyword "bad alias")]]]
      (rejects |(d/pull-many c p []))
      (rejects |(fast p))
      (assert (deep= (protect (fast p)) (protect (general p)))))
    (each q '[[:find (pull ?missing [:x]) :where [?e :name "none"]]
                [:find (pull ?e ?p) :where [?e :name ?p]]
                [:find (pull ?e [:x] 0) :where [?e :name "none"]]
                [:find (pull "bad" [:x]) :where [?e :name "none"]]
                [:find (typo ?e [:x]) :where [?e :name "none"]]
                [:find [[pull ?e [:x]] ...] :where [?e :name "none"]]]
      (rejects |(d/run c q {})))
    (rejects |(d/pull c [:name] "bad"))
    (rejects |(d/pull-many c [:name] nil))
    (rejects |(d/pull-many c [:name] [nil]))
    (rejects |(d/pull-many c [:name] [:name]))
    (rejects |(d/q c '[:find ?e]) "missing :where")
    (rejects |(d/q c '[:find (pull ?name [:db/id]) :where [?e :db/schema ?name]]))
    (each value [@[] [@{}] (symbol "nil")]
      (defn read-by [q] (d/run c q {} value))
      (def fast-query '[:find [(pull ?e [:name]) ...] :in ?v :where [?e :name ?v]])
      (def row-query '[:find (pull ?e [:name]) :in ?v :where [?e :name ?v]])
      (rejects |(read-by fast-query))
      (assert (deep= (protect (read-by fast-query)) (protect (read-by row-query)))))
    (rejects |(d/q c '[:find (pull ?e [:name]) . :in ?e :where [?e :name ?v]] "bad"))))

(defn- batches []
  (with [c (d/open ":memory:")]
    (def ops @[[:db/schema :tag {:many true :index false}]
               [:db/schema :owner {:type :ref :index false}]])
    (for i 0 1200
      (array/push ops {:db/id (symbol "p" i) :n i :tag [false i] :owner 'p0}))
    (def ids ((d/transact c ops) :tempids))
    (def all-ids (seq [i :range [0 1200]] (ids (symbol "p" i))))
    (def old (d/db c))
    (def first-id (first all-ids))
    (def missing (codec/uuid (codec/uuid-bytes 0)))
    (d/transact c [[:db/retract first-id :tag false]])
    (defn check [db n]
      (def subset (array/slice all-ids 0 n))
      (def absent (if (or (zero? n) (= db old)) 0 1))
      (defn below [i] (< i n))
      (def got (d/q db '[:find ?e ?x :where [?e :n ?i] [(below ?i)] [?e :tag ?x]]))
      (assert (= (- (* n 2) absent) (length got)))
      (assert (deep= (sorted got)
                     (sorted (d/q db '[:find ?e ?x :where [?e :n ?i] [(below ?i)]
                                        [?e :tag ?x] [?e :tag ?x]]))))
      (assert (= n (length (d/q db '[:find ?e :where [?e :n ?i] [(below ?i)] [?e :tag ?i]]))))
      (assert (= (- n absent)
                 (length (d/q db '[:find ?e :in ?v :where [?e :n ?i] [(below ?i)] [?e :tag ?v]] false))))
      (assert (= (- (* 3 n) absent) (length (store/scan db subset [:tag :n]))))
      (def objects (d/pull-many db [:db/id :n :tag] subset))
      (assert (= n (length objects)))
      (assert (deep= subset (map |($ :db/id) objects)))
      (assert (deep= (range n) (map |($ :n) objects)))
      (assert (deep= (sorted got)
                     (sorted (seq [obj :in objects v :in (obj :tag)] [(obj :db/id) v]))))
      (array/concat subset subset)
      (array/push subset missing)
      (assert (deep= (array/concat @[] objects objects) (d/pull-many db [:db/id :n :tag] subset)))
      (assert (= (* 2 n) (length (d/pull-many db [:db/id] subset))))
      (assert (deep= (sorted got)
                     (sorted (seq [[e _ v] :in (store/scan db subset [:tag :tag])] [e v]))))
      (unless (zero? n)
        (defn bad [i] (if (= i (dec n)) @[] i))
        (rejects |(d/q db '[:find ?e :where [?e :n ?i] [(below ?i)] [(bad ?i) ?x] [?e :tag ?x]])
                 "expected an immutable Janet value")))
    (each n [0 1 32 33 256 257 1001 1200] (check c n) (check old n))
    (each db [c old]
      (def children (d/q db '[:find [(pull ?e [{:owner [:n]}]) ...]
                               :in ?root :where [?e :owner ?root]] first-id))
      (assert (= 1200 (length children)))
      (assert (all |(= {:owner {:n 0}} $) children))
      (assert (= 1000 (length ((d/pull db [:_owner] first-id) :_owner))))
      (def all-children ((d/pull db '[{[:_owner :limit nil] [:n]}] first-id) :_owner))
      (assert (deep= (range 1200) (sorted (map |($ :n) all-children)))))
    (assert (= 1200 (length (store/scan c nil [:n]))))
    (assert (empty? (store/scan c [] [:n])))
    (assert (empty? (store/scan c nil [])))
    (assert (= 1200 (length (store/scan c all-ids (array/push (seq [i :range [0 1000]] (keyword i)) :n)))))
    (rejects |(store/scan c [first-id "bad"] [:n]))
    (rejects |(store/scan c [] ["n"]))
    (rejects |(store/scan c [:tag] [:n]))
    (rejects |(store/scan c [first-id] [:db/schema]))
    (assert (= 2 (length (store/scan c [:tag first-id] [:db/schema :n]))))
    # Preserve both bindings per entity when the join reads each ID once.
    (def rules '[[(pairs ?x ?n) [?e :tag ?x] [?e :n ?n]]])
    (assert (= 2400 (length (d/q old '[:find ?x ?n :in % :where (pairs ?x ?n)] rules))))
    (assert (= 2399 (length (d/q c '[:find ?x ?n :where [?e :tag ?x] [?e :n ?n]]))))
    (defn alternate [i] (if (even? i) first-id missing))
    (assert (= 600 (length (d/q c '[:find ?i :where [?e :n ?i] [(alternate ?i) ?k] [?k :tag 0]]))))
    (d/transact c [[:db.history/purge first-id :tag]])
    (rejects |(store/scan old [] [:n]))))

(defn- reverse-batches []
  (with [c (d/open ":memory:")]
    (def special [false 0 :key [1 2] {:a [false 0]} "A\0B" (codec/uuid (codec/uuid-bytes 0))])
    (defn key [i] (get special i (string i)))
    (def ops @[[:db/schema :field {:many true}]])
    (for i 0 1300 (array/push ops {:db/id (symbol "value" i) :field [(key i)]}))
    (for i 0 1001 (array/push ops {:input (key i) :i i}))
    (array/push ops {:input false :i 1001} {:input :missing :i 1002} {:db/id 'extra :field [false]})
    (def ids ((d/transact c ops) :tempids))
    (defn check [db extra?]
      (defn matches [limit]
        (defn below [i] (< i limit))
        (d/q db '[:find ?i ?e :where [?k :i ?i] [(below ?i)] [?k :input ?v] [?e :field ?v]]))
      (each n [0 1 2 32 33 994 995 996 1001 1003]
        (def expected (seq [i :range [0 (min n 1002)]]
                        [i (ids (symbol "value" (mod i 1001)))]))
        (when (and extra? (pos? n)) (array/push expected [0 (ids 'extra)]))
        (when (and extra? (> n 1001)) (array/push expected [1001 (ids 'extra)]))
        (assert (deep= (sorted expected) (sorted (matches n)))))
      (defn bad [i v] (if (= i 1000) @[] v))
      (rejects |(d/q db '[:find ?e :where [?k :i ?i] [?k :input ?v] [(bad ?i ?v) ?x]
                           [?e :field ?x]]) "expected an immutable Janet value"))
    (def initial (d/db c))
    (check c true)
    (d/transact c [[:db/schema :field {:many true :index false}]
                   [:db/retract (ids 'extra) :field false]])
    (def unindexed (d/db c))
    (check c false)
    (check initial true)
    (d/transact c [[:db/schema :field {:many true}] [:db/add (ids 'extra) :field false]])
    (check initial true)
    (check unindexed false)))

(defn- map-edits []
  (with [c (d/open ":memory:")]
    (def id (((d/transact c '[[:db/schema :tag {:many true}]
                              [:db/schema :label {:many true}]
                              {:db/id p :tag [false 1] :n 0 :text "a"}]) :tempids) 'p))
    (assert (false? ((d/transact c [{:db/id "unused" :tag [] :label []}]) :changed?)))
    (def many (d/db c))
    (def row {:db/id id :tag [false] :n 1 :text "b"})
    (d/transact c [[:db/retract id :tag 1] row [:db/schema :tag {}]])
    (def one (d/db c))
    (d/transact c [{:db/id id :n 2 :tag true :text "c"}])
    (assert (= false (d/value one id :tag)))
    (assert (= "b" (d/value one id :text)))
    (assert (= 2 (length (d/values many id :tag))))
    (rejects |(d/value many id :tag) "expected at most one value")
    (def ops [[:db/add id :n 3] {:db/id id :n 2 :tag true :text "c"}])
    (assert (false? ((d/transact c ops) :changed?)))
    (d/transact c [[:db/retract id :text "c"]])
    (def gap (d/db c))
    (d/transact c [[:db/add id :text "d"]])
    (assert (nil? (d/value gap id :text)))
    (assert (true? (d/value gap id :tag)))
    (def wide (tabseq [i :range [0 1100]] (keyword "k" i) i))
    (put wide :db/id id)
    (d/transact c [wide])
    (def pattern (tuple ;(keys wide)))
    (assert (= (table/to-struct wide) (d/pull c pattern id)))
    (assert (= (d/pull c pattern id)
               (first (d/q c '[:find [(pull ?e ?pattern) ...] :in ?pattern
                               :where [?e :n 2]] pattern))))
    (assert (= 1099 ((d/pull c '[*] id) :k1099)))
    (assert (false? ((d/transact c [wide]) :changed?)))))

(defn- indexing [path]
  (assert (= "00010a0f-107f-7a7b-80af-b0c0d0e0feff"
             (codec/uuid "\x00\x01\x0a\x0f\x10\x7f\x7a\x7b\x80\xaf\xb0\xc0\xd0\xe0\xfe\xff")))
  (def prefix (string/repeat "A" 512))
  (def uuid "018f7a30-0000-7000-8000-000000000000")
  (def xs ["" "Привет" "\"quoted\"" "a\0b" "\xff\xfe" "0123456789abcde" "0123456789abcdef"
           "0123456789abcdefg" uuid "018f7a30-0000-4000-8000-000000000000" false 1.5 :kw 'sym
           '[1 2] '(1 2) {:a "я" :b [false 0]} (string prefix "a") (string prefix "b")])
  (defn find-id [db x] (d/q db '[:find ?e . :in ?x :where [?e :tag ?x]] x))
  (defn check [db id]
    (assert (deep= (sorted xs) (sorted (d/values db id :tag))))
    (each x xs (assert (= id (find-id db x))))
    (assert (= id (find-id db {:b [false -0.0] :a "я"}))))
  (def id
    (with [reader (d/open path)]
      (with [writer (d/open path)]
        (def initial (d/transact writer [[:db/schema :tag {:many true}] {:db/id 'p :tag xs}]))
        (def e ((initial :tempids) 'p))
        (def before (d/db reader))
        (defn index-setting [b] [:db/schema :tag {:many true :index b}])
        (check reader e)
        (assert (false? ((d/transact writer [(index-setting true)]) :changed?)))
        (rejects |(d/transact writer [(index-setting 0)]))
        (d/transact writer [(index-setting false) [:db/add e :tag :new] [:db/retract e :tag uuid]])
        (def off (d/db reader))
        (defn count-indexed []
          ((first (sql/eval reader "SELECT count(*) AS n FROM facts WHERE a='tag' AND indexed=1")) :n))
        (assert (zero? (count-indexed)))
        (assert (= e (find-id reader :new)))
        (assert (nil? (find-id reader uuid)))
        (check before e)
        (rejects |(d/transact writer [[:db/schema :tag {:type :number :index true}]]))
        (assert (zero? (count-indexed)))
        (assert (= off (d/db reader)))
        (rejects |(d/transact writer [[:db/schema :tag {:index false}]]))
        (rejects |(sql/eval writer
                    "INSERT INTO facts(e,a,v,added,indexed) SELECT e,a,v,2,0 FROM facts
                     WHERE a='tag' AND added=1 AND slot=0 LIMIT 1"))
        (rejects |(sql/eval writer "UPDATE facts SET slot=1 WHERE slot=0"))
        (d/transact reader [(index-setting true) [:db/set e :tag xs]])
        (assert (= (+ 2 (length xs)) (count-indexed)))
        (assert (= e (find-id off :new)))
        (check writer e)
        (d/transact writer [(index-setting false)])
        e)))
  (with [c (d/open path)]
    (check c id)
    (assert (false? ((d/value c :tag :db/schema) :index)))
    (d/transact c [[:db/purge id :tag (last xs)]])
    (assert (nil? (find-id (d/as-of c :tx 1) (last xs))))
    (assert (= id (find-id c (string prefix "a"))))))

(defn- rollback-batch []
  (with [c (d/open ":memory:")]
    (def ops (seq [i :range [0 100]] {:n i}))
    (sql/eval c `CREATE TEMP TRIGGER interrupt BEFORE INSERT ON facts
                  WHEN (SELECT count(*) FROM facts)=99
                  BEGIN SELECT raise(ABORT,'interrupted'); END;`)
    (rejects |(d/transact c ops) "interrupted")
    (assert (zero? ((d/db c) :tx)))
    (assert (empty? (d/q c '[:find ?e :where [?e :n ?v]])))
    (sql/eval c "DROP TRIGGER interrupt")
    (d/transact c ops)
    (def snapshot (d/db c))
    (def mixed (seq [[id v] :in (d/q c '[:find ?e ?v :where [?e :n ?v]])] [:db/add id :n (inc v)]))
    (array/push mixed [:db/schema :n {:type :string :index false}])
    (rejects |(d/transact c mixed))
    (assert (= snapshot (d/db c)))
    (assert (deep= (sorted (d/q c '[:find [?i ...] :where [?e :n ?i]])) (range 100)))
    (sql/eval c `CREATE TEMP TABLE audit(n);
                 CREATE TEMP TRIGGER skip BEFORE INSERT ON facts
                 BEGIN INSERT INTO audit VALUES(1); SELECT raise(IGNORE); END;`)
    (rejects |(d/transact c (array/slice mixed 0 3)) "unexpected fact count")
    (assert (= snapshot (d/db c)))
    (assert (empty? (sql/eval c "SELECT * FROM audit")))))

(defn main [&]
  (def dir (string (os/getenv "TMPDIR" "/tmp") "/tri-" (codec/uuid (os/cryptorand 16))))
  (assert (os/mkdir dir))
  (def file (string dir "/test.sqlite"))
  (defer (do (each name (os/dir dir) (os/rm (string dir "/" name))) (os/rmdir dir))
    (foreign-db file)
    (os/rm file)
    (indexing file)
    (os/rm file)
    (persistence file)
    (concurrent file))
  (pull-queries)
  (pull-refs)
  (pull-errors)
  (batches)
  (reverse-batches)
  (map-edits)
  (rollback-batch)
  (transactions)
  (queries)
  (fact-keys)
  (rules-test)
  (purges)
  (late-edit))
