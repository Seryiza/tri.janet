(import ./store)
(import ./transaction)
(import ./query)
(import ./pull :as projection)

(def open "Open a database file or \":memory:\"." store/open)
(def close "Close the connection and all its snapshots." store/close)
(def db "Capture the latest committed transaction on a connection." store/db)
(def as-of "Select a snapshot by :tx or :at-ms, bounded by the source." store/as-of)
(def value "Read one value, nil if absent, or fail on multiple values." store/value)
(def values :shadow "Read all values for an entity and attribute." store/read-values)
(def transact "Atomically apply operations or a function from a snapshot to operations."
  transaction/transact)

(defn pull-many
  "Project a pattern over UUIDs in order, skipping empty results."
  [source pattern ids]
  (store/read-view source |(projection/many $ pattern ids)))

(defn pull
  "Project a pattern over one UUID, returning a struct or nil."
  [source pattern id]
  (first (pull-many source pattern [id])))

(defn run
  "Run a stored query with an explicit map of function names to functions."
  [source query functions & args]
  (store/read-view source (fn [view] (query/run view query functions args))))

(defmacro q
  "Run a quoted query with functions captured from the caller's lexical scope."
  [source query & args]
  (assert (and (tuple? query) (= 'quote (first query))) "expected a quoted query literal")
  (def names @[])
  (def clauses (query 1))
  (def where (index-of :where clauses))
  (each clause (if where (tuple/slice clauses (inc where)) [])
    (when (and (tuple? clause) (tuple? (first clause)) (= :parens (tuple/type (first clause))))
      (def f (first (first clause)))
      (assert (symbol? f))
      (array/push names (tuple 'quote f) f)))
  ~(,run ,source ,query (,struct ,;names) ,;args))
