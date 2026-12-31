(import ../tri :as d)
(import ../tri/codec)
(import sqlite3 :as sql)

# JANET_PATH="$PWD/jpm_tree/lib" janet -w strict bench/tri.janet
# Copy bench/ next to the older tri/ to run the same workload there.
(var- slots? (with [c (d/open ":memory:")]
               (some |(= "slot" ($ :name)) (sql/eval c "PRAGMA table_info(facts)"))))
(var- pull-many (get-in (require "../tri") ['pull-many :value]))
(def fields [:org/title :org/value :org/entry :doc/text :part/next :org/key :org/layout])
(defn ms [] (* 1000 (os/clock :monotonic)))
(defn fmt [x] (string/format "%.3f" x))
(defn median [n f]
  (f)
  (def times (seq [_ :range [0 n]]
               (gccollect)
               (def t (ms))
               (f)
               (- (ms) t)))
  ((sorted times) (math/floor (/ n 2))))
(defn- us [f] (fmt (* 1000 (median 9 f))))
(defn- size [path] (fmt (/ (os/stat path :size) 1048576)))
(defn part [i] (symbol "p" i))
(defn root [i] (symbol "r" i))
(defn- path-of [i] (string "wiki/" i ".org"))
(defn schema [selective]
  (def ops (seq [a :in [:doc/first :part/next :part/parent :part/doc]] [:db/schema a {:type :ref}]))
  (when (and slots? selective)
    (each a [:doc/text :org/entry :org/layout] (array/push ops [:db/schema a {:index false}])))
  ops)

# Ten sections per small file, or a single 1 MiB file in fixed-width sections.
(defn document [ops i n]
  (def small (= n 10))
  (def start (* i n 4))
  (def out @"")
  (def record @{:db/id (root i) :doc/first (part start)})
  (when small (put record :doc/path (path-of i)))
  (array/push ops record)
  (for j 0 n
    (def k (+ (* i n) j))
    (def h (* 4 k))
    (def depth (mod j 16))
    (def nl (if (and (not small) (zero? (mod j 3))) "\r\n" "\n"))
    (def stars (if (zero? depth) "* " "** "))
    (def title (if small (string "Тема " i "." j) (string "Лекция " j)))
    (def gap (cond small ": " (even? j) ":    " ":\t"))
    (def entry (string "- Note " k " [2026-01-01 Thu]" nl))
    (def header (string stars title nl ":PROPERTIES:" nl ":RATING" gap "04" nl
                        ":END:" nl ":LOGBOOK:" nl entry))
    (def body
      (if small
        (string ":END:\nЗаметка " k (if (zero? (mod k 100)) " Альпинизм" "") " "
                (string/join (seq [m :range [0 8]]
                  (string "Лекция " (mod (+ k (* 241 m)) 3017) " о связях документов и планах на неделю.")) " ") "\n")
        (let [raw (string ":END:" nl "Текст " j " — λ \"#\" " nl)
              end (if (= j (dec n)) "" nl)
              len (- (/ 1048576 n) (length header) (length raw) (length end))
              word (if (= n 512) "Это заметка с русским текстом. " "x")]
          (string raw (string/repeat word (math/floor (/ len (length word))))
                  (string/repeat "x" (mod len (length word))) end))))
    (buffer/push-string out header body)
    (each [off a v layout]
          [[0 :org/title title [stars nl]]
           [1 :org/value "04" [(string ":PROPERTIES:" nl ":") gap (string nl ":END:" nl ":LOGBOOK:" nl)]]
           [2 :org/entry entry] [3 :doc/text body]]
      (def id (+ h off))
      (def parent (cond (pos? off) (part h) (zero? depth) (root i) (part (- h (* 4 depth)))))
      (def row @{:db/id (part id) :part/doc (root i) :part/parent parent a v})
      (when (< (inc id) (+ start (* 4 n))) (put row :part/next (part (inc id))))
      (when layout (put row :org/layout layout))
      (when (= 1 off) (put row :org/key "RATING"))
      (array/push ops row)))
  (string out))

(defn members [db document-id]
  (d/q db '[:find [?e ...] :in ?document-id :where [?e :part/doc ?document-id]] document-id))

(defn parts [db document-id pattern]
  (d/run db '[:find [(pull ?p ?pattern) ...] :in ?doc ?pattern
              :where [?p :part/doc ?doc]] {} document-id pattern))

(defn assemble [db document-id items]
  (def by-id (tabseq [item :in items] (item :db/id) item))
  (def out @"")
  (var id (d/value db document-id :doc/first))
  (while id
    (def item (assert (by-id id) "missing link or cycle"))
    (put by-id id nil)
    (def layout (item :org/layout))
    (cond (item :org/key)
          (buffer/push-string out (layout 0) (item :org/key) (layout 1) (item :org/value) (layout 2))
          layout (buffer/push-string out (layout 0) (item :org/title) (layout 1))
          (buffer/push-string out (or (item :org/entry) (item :doc/text))))
    (set id (get-in item [:part/next :db/id])))
  (assert (empty? by-id))
  (string out))

(defn assemble-triples [db document-id triples]
  (def by-id @{})
  (each [e a v] triples
    (unless (by-id e) (put by-id e @[nil nil nil nil]))
    (put (by-id e) (case a :part/next 0 :org/key 2 :org/layout 3 1) v))
  (def out @"")
  (var id (d/value db document-id :doc/first))
  (while id
    (def [link val key layout] (assert (by-id id) "missing link or cycle"))
    (put by-id id nil)
    (cond key (buffer/push-string out (layout 0) key (layout 1) val (layout 2))
          layout (buffer/push-string out (layout 0) val (layout 1))
          (buffer/push-string out val))
    (set id link))
  (assert (empty? by-id))
  (string out))

(defn- render [db document-id grouped]
  (if (and grouped pull-many)
    (assemble db document-id (parts db document-id [:db/id ;fields]))
    (assemble-triples db document-id
      (seq [a :in fields
            [e v] :in (d/run db [:find '?e '?v :in '?d :where ['?e :part/doc '?d] ['?e a '?v]]
                            {} document-id)]
        [e a v]))))

(defn- personal [path n]
  (def ops (schema true))
  (var expected nil)
  (for i 0 n
    (def body (document ops i 10))
    (when (= i 42) (set expected body)))
  (assert (= 8279 (length expected)))
  (with [c (d/open path)] (d/transact c ops))
  (print "files=" n " MiB=" (size path))
  (array/clear ops)
  (with [c (d/open path)]
    (for i 0 2000
      (array/push ops {:contact/name (string "Имя " i) :contact/email (string "p" i "@example.org")
                       :contact/phone (string "+996000" i)}
                      {:task/title (string "Задача " i) :task/done (even? i)}))
    (for i 0 12000
      (array/push ops {:tx/payee (string "Магазин " (mod i 1501))
                       :tx/month (mod i 120) :tx/minor (+ 100 (mod (* 43 i) 50000))
                       :tx/currency :KGS :tx/category (mod i 23)}))
    (def start (ms))
    (d/transact c ops)
    (print "add-70000-facts-ms=" (fmt (- (ms) start)))
    (array/clear ops))
  (print "mixed-MiB=" (size path))
  (with [c (d/open path)]
    (defn read-file [grouped]
      (def db (d/db c))
      (def id (d/q db '[:find ?e . :in ?path :where [?e :doc/path ?path]] (path-of 42)))
      (assert (= expected (render db (assert id) grouped))))
    (def total (sum (seq [i :range [3 12000 120]] (+ 100 (mod (* 43 i) 50000)))))
    (defn month []
      (def rows (d/q c '[:find ?e ?v :where [?e :tx/month 3] [?e :tx/minor ?v]]))
      (assert (and (= 100 (length rows)) (= total (sum (map last rows))))))
    (print "file-ms=" (fmt (median 5 |(read-file false)))
           " group-ms=" (fmt (median 5 |(read-file true))) " month-ms=" (fmt (median 5 month)))
    (when (and pull-many (= n 1000))
      (def ids (d/q c '[:find [?e ...] :where [?e :tx/minor ?v]]))
      (each count-ids [33 257 1000 6000 12000]
        (def subset (array/slice ids 0 count-ids))
        (print "pull-many ids=" count-ids " ms="
               (fmt (median 5 |(assert (= count-ids (length (pull-many c [:tx/minor] subset))))))))
      (print "pull all ms=" (fmt (median 5 |(assert (= 12000 (length
        (d/run c '[:find [(pull ?e [:tx/minor]) ...] :where [?e :tx/minor ?v]] {}))))))))
    (document ops n 10)
    (def start (ms))
    (d/transact c ops)
    (print "add-document-ms=" (fmt (- (ms) start)))
    (array/clear ops)))

(defn- reverse-joins []
  (with [c (d/open ":memory:")]
    (def prefix (string/repeat "x" 150))
    (defn value [i] (string prefix i))
    (def ops (seq [i :range [0 12000]] {:body (value i)}))
    (def sizes [1 32 33 995 1001 2500 12000])
    (loop [n :in sizes i :range [0 n]]
      (array/push ops {(keyword "keys" n) (value i)}))
    (d/transact c ops)
    (array/clear ops)
    (defn measure [view n]
      (def query [:find '?e '?v :where ['?k (keyword "keys" n) '?v] ['?e :body '?v]])
      (fmt (median 5 |(assert (= n (length (d/run view query {})))))))
    (each with-index [true false]
      (unless with-index (d/transact c [[:db/schema :body {:index false}]]))
      (def snapshot (d/db c))
      (d/transact c [{:other with-index}])
      (each n sizes
        (print "reverse indexed=" with-index " keys=" n " ms=" (measure c n)
               " historical-ms=" (measure snapshot n))))))

(defn- history [path p]
  (def initial (os/stat path :size))
  (with [c (d/open path)]
    (defn step [i] (assert ((d/transact c [[:db/add p :org/value (string i)]]) :changed?)))
    (def sizes (seq [i :range [1 12]]
                 (sql/eval c "PRAGMA wal_checkpoint(TRUNCATE)")
                 (step i)
                 (os/stat (string path "-wal") :size)))
    (for i 12 9001 (step i))
    (def start (ms))
    (for i 9001 10001 (step i))
    (print "last-1000-us/update=" (fmt (- (ms) start)) " WAL-bytes=" ((sorted sizes) 5))
    (defn past [i] (assert (= (string i) (d/value (d/as-of c :tx (inc i)) p :org/value))))
    (print "current-us=" (us |(assert (= "10000" (d/value c p :org/value))))
           " early-us=" (us |(past 50)) " recent-us=" (us |(past 9991))
           " past-match-us=" (us |(assert (= p (d/q (d/as-of c :tx 51)
                                                '[:find ?e . :where [?e :org/value "50"]])))))
    (def args ["org/value" (codec/encode p)])
    (def point (if slots? "SELECT e,a,v FROM facts WHERE a IN (?) AND e IN (?) AND "
                        "SELECT e,v FROM facts WHERE a=? AND e=? AND "))
    (defn plan [stmt params]
      (print stmt " " (string/join
        (map |($ :detail) (sql/eval c (string "EXPLAIN QUERY PLAN " stmt) params)) " / ")))
    (def current (string point (if slots? "slot=0" "revoked IS NULL")))
    (plan current args)
    (unless slots?
      (def pinned (string/replace "facts" "facts INDEXED BY current_eav" current))
      (plan pinned args)
      (print "raw-us=" (us |(sql/eval c current args)) " pinned-us=" (us |(sql/eval c pinned args))))
    (def historical (get-in (require "../tri/store") ['historical-one :value]))
    (each tx [51 9992]
      (print "tx=" tx)
      (plan (or historical
                (string point (if slots? "slot<=?3 AND (revoked>?3 OR (slot=0 AND added<=?3))"
                                  "added<=?3 AND (revoked IS NULL OR revoked>?3)")))
            [;args tx])))
  (print "history-growth-KiB=" (/ (- (os/stat path :size) initial) 1024)))

(defn- edits [path id document-id original]
  (def rating (string/replace ":RATING:    04" ":RATING:    05" original))
  (def title (string/replace "Лекция 0" "Изменено" rating))
  (def log-line "- Новая запись\r\n")
  (def final (string/replace ":END:\r\nТекст 0" (string log-line ":END:\r\nТекст 0") title))
  (with [c (d/open path)]
    (defn edit [ops added revoked]
      (def tx ((d/transact c ops) :tx))
      (def row (first (sql/eval c "SELECT sum(added=?1) AS a,sum(revoked=?1) AS r FROM facts" [tx])))
      (assert (and (= added (row :a)) (= revoked (row :r)))))
    (edit [[:db/add (id 1) :org/value "05"]] 1 1)
    (edit [[:db/add (id 0) :org/title "Изменено"]] 1 1)
    (edit [[:db/add (id 2) :part/next 'new]
           {:db/id 'new :org/entry log-line :part/next (id 3) :part/parent (id 0)
            :part/doc (d/value c (id 0) :part/doc)}] 5 1))
  (with [c (d/open path)]
    (each [i bytes] (pairs [original rating title final])
      (assert (= bytes (render (d/as-of c :tx (inc i)) document-id true))))))

(defn- large [path n selective]
  (def ops (schema selective))
  (def expected (document ops 0 n))
  (assert (= 1048576 (length expected)))
  (gccollect)
  (def start (ms))
  (def ids (with [c (d/open path)] ((d/transact c ops) :tempids)))
  (print "sections=" n " selective=" (and slots? selective)
         " import-ms=" (fmt (- (ms) start)) " MiB=" (size path))
  (def document-id (ids (root 0)))
  (defn id [i] (ids (part i)))
  (with [c (d/open path)]
    (defn lookup [i a]
      (def v (d/value c (id i) a))
      (us |(assert (= (id i) (d/run c [:find '?e '. :in '?v :where ['?e a '?v]] {} v)))))
    (defn reverse-ref []
      (assert (= 3 (length (d/q c '[:find ?e :in ?p :where [?e :part/parent ?p]] (id 4))))))
    (print "facts=" ((first (sql/eval c "SELECT count(*) AS n FROM facts")) :n)
           " title-us=" (lookup 0 :org/title) " text-us=" (lookup 3 :doc/text)
           " reverse-us=" (us reverse-ref))
    (defn read-all [grouped] (fmt (median 3 |(assert (= expected (render (d/db c) document-id grouped))))))
    (print "whole-ms=" (read-all false) " pull-ms=" (if pull-many (read-all true) "-")))
  (when (and (= n 4096) selective) (edits path id document-id expected))
  (when (= n 512)
    (when (and slots? (not selective))
      (def copy (string path "-current"))
      (with [c (d/open path)] (sql/eval c "VACUUM INTO ?" [copy]) (sql/eval c "VACUUM"))
      (with [c (d/open copy)]
        (sql/eval c "DROP INDEX ave; CREATE INDEX ave ON facts(a,v,e) WHERE indexed=1 AND slot=0; VACUUM"))
      (print "current-only index")
      (history copy (id 1))
      (print "same data with all versions indexed"))
    (history path (id 1)))
  (with [c (d/open path)]
    (def mixed (seq [i :range [0 100]] [:db/add (id (+ 5 (* 4 i))) :org/value "05"]))
    (def t (ms))
    (d/transact c mixed)
    (print "100-replacements-ms=" (fmt (- (ms) t)))
    (assert (not ((d/transact c mixed) :changed?)))
    (assert (= expected (render (d/as-of c :tx 1) document-id true)))
    (def t2 (ms))
    (d/transact c [[:db.purge/entity (id 4)]])
    (print "purge-ms=" (fmt (- (ms) t2)))
    (assert (nil? (d/value c (id 4) :org/title)))
    (assert (empty? (sql/eval c "PRAGMA foreign_key_check")))
    (assert (= "ok" ((first (sql/eval c "PRAGMA integrity_check")) :integrity_check)))))

(defn main [&]
  (with [c (sql/open ":memory:")]
    (print "Janet " janet/version " SQLite " ((first (sql/eval c "SELECT sqlite_version() AS v")) :v)))
  (def dir (string (os/getenv "TMPDIR" "/tmp") "/tri-" (codec/uuid (os/cryptorand 16))))
  (assert (os/mkdir dir))
  (defer (do (each name (os/dir dir) (os/rm (string dir "/" name))) (os/rmdir dir))
    (each n [512 4096]
      (when slots? (large (string dir "/" n "-all") n false))
      (large (string dir "/" n) n true)
      (file/flush stdout))
    (each n [100 1000]
      (personal (string dir "/" n) n)
      (file/flush stdout))
    (when slots? (reverse-joins))))
