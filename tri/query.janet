(import ./codec)
(import ./store)
(import ./pull)

(defn- variable? [x]
  (and (symbol? x) (string/has-prefix? "?" (string x))))

(defn- resolve [row x]
  (if (variable? x) (row x) x))

(defn- bind [row term value]
  (cond (nil? value) nil
        (and (variable? term) (not (has-key? row term))) (put (merge row) term value)
        (= (resolve row term) value) row))

(defn- join [rows terms tuples]
  (def key (find-index |(and (variable? $) (has-key? (first rows) $)) terms))
  (def index (when key (group-by |($ key) tuples)))
  (def out @[])
  (each row rows
    (each candidate (if index (get index (row (terms key)) []) tuples)
      (var matched row)
      (for i 0 (length terms)
        (when matched (set matched (bind matched (terms i) (candidate i)))))
      (when matched (array/push out matched))))
  out)

(defn- fact-join [view rows [e a v] rule-scans]
  # Attribute names must be valid schema keys even when the plan skips schema lookup.
  (codec/encode a)
  (def first-row (first rows))
  (def entity-bound? (has-key? first-row e))
  (def value-bound? (has-key? first-row v))
  (def bound? (or entity-bound? value-bound?))
  (when (and bound? (> (length rows) 1))
    # Check keys in lookup order before batching, including values filtered by join.
    (def checked @{})
    (loop [row :in rows key :in [(resolve row e) (resolve row v)]
           :unless (or (nil? key) (string? key) (checked key))]
      (codec/encode key)
      (put checked key true)))
  (def value (resolve first-row v))
  (def shared? (and entity-bound? (not (nil? value))
                    (or (not (variable? v)) (all |(= ($ v) value) rows))))
  (def candidates
    (cond
      (and bound? (= 1 (length rows)))
      (store/facts view a (resolve first-row e) value)
      (and entity-bound? (or (nil? value) shared? (> (length rows) 32)))
      (store/candidates view a (distinct (map |($ e) rows)) (when shared? value))
      (and value-bound? (variable? e) (not entity-bound?) (not (and rule-scans (rule-scans a))))
      (store/reverse-facts view a (distinct (map |($ v) rows)))
      (and bound? (<= (length rows) 32))
      (mapcat (fn [[id x]] (store/facts view a id x))
              (distinct (map |[(resolve $ e) (resolve $ v)] rows)))
      # Rule variables only come from stored facts. Reuse full scans across iterations.
      (and rule-scans (variable? e) (variable? v))
      (do
        (unless (rule-scans a) (put rule-scans a (store/facts view a nil nil)))
        (rule-scans a))
      (store/facts view a (unless (variable? e) e) (unless (variable? v) v))))
  (if (and entity-bound? value-bound?)
    (let [matches (frequencies candidates)]
      (filter |(matches [($ e) ($ v)]) rows))
    (join rows [e v] candidates)))

(defn- call [rows known functions clause]
  (def [expr result] clause)
  (def name (first expr))
  (def f (get functions name))
  (assertf (and (symbol? name) (or (function? f) (cfunction? f))) "unknown function %v" name)
  (assert (or (= 1 (length clause)) (and (= 2 (length clause)) (variable? result)))
          "invalid function clause")
  (def args (tuple/slice expr 1))
  (each arg args (when (variable? arg) (assertf (has-key? known arg) "unbound argument %v" arg)))
  (when result (put known result true))
  (keep (fn [row]
          (def value (apply f (map |(resolve row $) args)))
          (if result (bind row result value) (when value row)))
        rows))

(defn- solve [view clauses inputs functions relations &opt rule-scans step fresh]
  (def known (merge inputs))
  (var rows @[inputs])
  (each [i clause] (pairs clauses)
    (assert (and (tuple? clause) (not (empty? clause))) "invalid clause")
    (def name (first clause))
    (def rel (get relations name))
    (cond
      rel
      (let [terms (tuple/slice clause 1)]
        (assertf (= (length terms) (rel :arity)) "wrong arity for rule %v" name)
        (each x terms (when (variable? x) (put known x true)))
        (unless (empty? rows)
          (def matches (if (= step i) (get fresh name []) (keys (rel :seen))))
          (set rows (join rows terms matches))))
      (tuple? name)
      (set rows (call rows known functions clause))
      (do
        (def [e a v] clause)
        (assert (and (= 3 (length clause)) (keyword? a) (not (nil? v))
                     (or (variable? e) (keyword? e) (string? e)))
                "invalid fact or unknown rule")
        (each x [e v] (when (variable? x) (put known x true)))
        (unless (empty? rows) (set rows (fact-join view rows clause rule-scans))))))
  [known rows])

(defn- check-fields [known names]
  (each x names (assertf (and (variable? x) (has-key? known x)) "unbound result %v" x)))

(defn- derive [view rules]
  (assert (indexed? rules) "expected a collection of rules")
  (def relations @{})
  (each rule rules
    (assert (and (tuple? rule) (> (length rule) 1) (tuple? (first rule))) "invalid rule")
    (def [name & vars] (first rule))
    (assert (and (symbol? name) (not (variable? name)) (not (empty? vars)) (all variable? vars))
            "expected a rule name and variables")
    (for i 1 (length rule)
      (def op (first (rule i)))
      (assertf (not (tuple? op)) "function %v is not allowed in rules" (first op)))
    (unless (relations name) (put relations name {:arity (length vars) :seen @{}}))
    (assert (= (length vars) ((relations name) :arity)) "inconsistent rule arity"))
  (def scans @{})
  (var fresh nil)
  (while (or (nil? fresh) (not (empty? fresh)))
    (def pending @{})
    (each [head & body] rules
      (def [name & fields] head)
      (def seen ((relations name) :seen))
      (def calls (seq [[i part] :pairs body :when (relations (first part))] i))
      # Visit every body once to check it even if recursion has no seed facts.
      (each step (if fresh calls [nil])
        (def [known rows] (solve view body {} {} relations scans step fresh))
        (check-fields known fields)
        (each row rows
          (def candidate (tuple ;(map row fields)))
          (unless (seen candidate)
            (unless (pending name) (put pending name @[]))
            (array/push (pending name) candidate)
            (put seen candidate true)))))
    (set fresh pending))
  relations)

(defn- project [view fields clauses bindings functions relations]
  (def nested? (and (tuple? (first fields)) (= :brackets (tuple/type (first fields)))))
  (def names (if nested? (first fields) fields))
  (def scalar? (and (not nested?) (= '. (get names 1))))
  (def collection? (and nested? (= '... (get names 1))))
  (assert (and (not (empty? names)) (or (not nested?) (= 1 (length fields)))
               (or (not (or scalar? collection?)) (= 2 (length names))))
          "invalid :find")
  (def columns (if (or scalar? collection?) [(first names)] names))
  (def patterns @{})
  (def vars (array/slice columns))
  (loop [[i col] :pairs columns :when (tuple? col)]
    (assert (and (= :parens (tuple/type col)) (= 'pull (first col))
                 (= 3 (length col)) (variable? (col 1))) "invalid pull expression")
    (def pattern (resolve bindings (col 2)))
    (assert (tuple? pattern) "expected a pull pattern or :in variable")
    (put patterns i pattern)
    (put vars i (col 1)))
  (when (and collection? (patterns 0) (view :current?) (= 1 (length clauses))
             (tuple? (first clauses)) (= 3 (length (first clauses))))
    (def [e a v] (first clauses))
    (def value (resolve bindings v))
    (when (and (= e (vars 0)) (not (has-key? bindings e)) (keyword? a)
               (not= a :db/schema) (not (nil? value)))
      (codec/encode a)
      (def pattern (patterns 0))
      (break ((pull/project view {pattern []} [a value]) pattern))))
  (def [known rows] (solve view clauses bindings functions relations))
  (check-fields known vars)
  (var result (distinct (map (fn [row] (tuple ;(map row vars))) rows)))
  (when (or scalar? (and nested? (not collection?)))
    (assert (<= (length result) 1) "expected at most one distinct result"))
  (unless (empty? patterns)
    (def requests @{})
    (eachp [i pattern] patterns
      (unless (requests pattern) (put requests pattern @[]))
      (def ids (requests pattern))
      (when (and (empty? result) (has-key? bindings (vars i)))
        (assert (codec/uuid? (bindings (vars i))) "expected UUIDv7 entity ids"))
      (each row result (array/push ids (row i))))
    (def objects (pull/project view requests))
    (set result (seq [row :in result]
                  (tuple ;(seq [[i v] :pairs row]
                            (if (patterns i) ((objects (patterns i)) v) v))))))
  (cond collection? (map first result)
        scalar? (first (first result))
        nested? (first result)
        result))

(defn run [view query functions args]
  (assert (and (tuple? query) (= :find (first query))) "expected :find")
  (def where (assert (index-of :where query) "missing :where"))
  (def in-pos (index-of :in query))
  (assert (and (< where (dec (length query))) (or (not in-pos) (< in-pos where)))
          "invalid query")
  (def inputs (if in-pos (tuple/slice query (inc in-pos) where) []))
  (assert (= (length inputs) (length args)) "wrong number of inputs")
  (def bindings @{})
  (var rules [])
  (each [i name] (pairs inputs)
    (assert (and (or (variable? name) (= '% name)) (= i (index-of name inputs))
                 (not (nil? (args i)))) "invalid :in")
    (if (= '% name) (set rules (args i)) (put bindings name (args i))))
  (project view (tuple/slice query 1 (or in-pos where)) (tuple/slice query (inc where))
           bindings functions (derive view rules)))
