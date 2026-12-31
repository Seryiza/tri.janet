(import ./codec)
(import ./store)

(defn- field [form nested]
  (def opts (if (keyword? form) [form] form))
  (assert (and (tuple? opts) (odd? (length opts))) "invalid pull field")
  (def a (first opts))
  (assert (and (keyword? a) (not= a :db/schema)) "invalid pull attribute")
  (codec/encode a)
  (def slash (string/find "/_" a))
  (def offset (if slash (inc slash) (when (string/has-prefix? "_" a) 0)))
  (def spec @{:nested nested})
  (when offset
    (assert (< (inc offset) (length a)) "invalid reverse attribute")
    (def source (keyword (string/slice a 0 offset) (string/slice a (inc offset))))
    (codec/encode source)
    (put spec :reverse source))
  (loop [i :range [1 (length opts) 2]]
    (def k (opts i))
    (def x (opts (inc i)))
    (assert (and (not (has-key? spec k))
                 (case k
                   :as (or (keyword? x) (string? x))
                   :limit (or (nil? x) (and (number? x) (< 0 x) (<= x 9007199254740991)
                                            (= x (math/floor x))))
                   :default (and (not= a :db/id) (not (nil? x)))
                   false)) "invalid pull option")
    (unless (nil? x) (codec/encode x))
    # Keep explicit nil until the schema determines the default limit.
    (put spec k (if (nil? x) false x)))
  (unless (spec :as) (put spec :as a))
  [a spec])

(defn- plan [view pattern children]
  (def specs @{})
  (def outputs @{})
  (defn add [form &opt nested]
    (def [a spec] (field form nested))
    (assert (not (specs a)) "duplicate pull attribute")
    (assert (not (outputs (spec :as))) "duplicate pull output key")
    (put outputs (spec :as) true)
    (put specs a spec))
  (var wildcard false)
  (each form pattern
    (cond
      (= '* form) (do (assert (not wildcard) "duplicate wildcard") (set wildcard true))
      (struct? form)
      (do
        (assert (not (empty? form)) "empty nested pull")
        (eachp [key nested] form
          (assert (tuple? nested) "expected a nested pull pattern")
          (add key nested)
          (unless (children nested) (put children nested @[]))))
      (add form)))
  (when wildcard
    (unless (specs :db/id) (add :db/id))
    (each a (store/attributes view)
      (unless (specs a)
        (assert (not (outputs a)) "duplicate pull output key")
        (put specs a @{:as a}))))
  (def schema (store/schemas view (distinct (seq [[a spec] :pairs specs :unless (= a :db/id)]
                                              (or (spec :reverse) a)))))
  (def direct @[])
  (def backlinks @[])
  (var defaults? false)
  (def deferred @[])
  (eachp [a spec] specs
    (def back (spec :reverse))
    (def rule (schema (or back a)))
    (def ref? (= :ref (get rule :type)))
    (def many? (or back (get rule :many)))
    (assert (or ref? (not (or back (spec :nested)))) "pull traversal requires :ref")
    (assert (or many? (not (has-key? spec :limit))) "pull limit requires a many field")
    (put spec :many many?)
    (put spec :ref ref?)
    (when many? (put spec :limit (get spec :limit 1000)))
    (when (has-key? spec :default) (set defaults? true))
    (when (or many? (spec :nested) (has-key? spec :default)) (array/push deferred spec))
    (cond back (array/push backlinks spec)
          (not= a :db/id) (array/push direct a)))
  [specs direct backlinks defaults? deferred wildcard])

(defn- collect [view pattern ids children selection]
  (assert (all codec/uuid? ids) "expected UUIDv7 entity ids")
  (def [specs direct backlinks defaults? deferred wildcard] (plan view pattern children))
  (def id-key (get (specs :db/id) :as))
  (def objects @{})
  (defn add [item spec value]
    (def k (spec :as))
    (def many (spec :many))
    (when many
      (unless (item k) (put item k @[]))
      (when (and (spec :limit) (>= (length (item k)) (spec :limit))) (break)))
    (def nested (spec :nested))
    (when nested (array/push (children nested) value))
    (def v (if (and (spec :ref) (not nested)) {:db/id value} value))
    (if many (array/push (item k) v) (put item k v)))
  (def cache @{})
  (defn visit [row]
    (def raw (string (row :e)))
    (unless (cache raw)
      (def id (codec/decode (row :e)))
      (def item @{})
      (put objects id item)
      (put cache raw item))
    (when (row :a)
      (add (cache raw) (specs (keyword (row :a))) (codec/decode (row :v)))))
  (if selection (store/each-match view selection direct visit) (store/each-row view ids direct visit))
  # An incoming link or a default alone does not prove the entity still exists.
  (when (and (not selection) (not wildcard) (or id-key defaults? (not (empty? backlinks))))
    (each id (store/visible-ids view (filter |(not (objects $)) ids))
      (put objects id @{})))
  (each spec backlinks
    (each [source target] (store/reverse-facts view (spec :reverse) (keys objects))
      (when (objects target) (add (objects target) spec source))))
  (fn [results]
    (def out (if selection @[] @{}))
    (eachp [id item] objects
      (when id-key (put item id-key id))
      (each spec deferred
        (def k (spec :as))
        (def v (item k))
        (def nested (results (spec :nested)))
        (cond
          (nil? v) (put item k (spec :default))
          (spec :many)
          (let [xs (if nested (keep nested v) v)]
            (put item k (unless (empty? xs) (tuple ;xs))))
          nested (put item k (nested v))))
      (def obj (unless (empty? item) (table/to-struct item)))
      (if selection (array/push out obj) (put out id obj)))
    out))

# Group all requests at one depth before following any references.
(defn project [view requests &opt selection]
  (def children @{})
  (def pending (tabseq [[pattern ids] :pairs requests]
                 pattern (collect view pattern (distinct ids) children selection)))
  (def results (if (empty? children) {} (project view children)))
  (tabseq [[pattern finish] :pairs pending] pattern (finish results)))

(defn many [view pattern ids]
  (assert (tuple? pattern) "expected a pull pattern")
  (assert (indexed? ids) "expected UUIDv7 entity ids")
  (def objects ((project view {pattern ids}) pattern))
  (keep objects ids))
