(import ../tri :as d)
(import ./tri :as b)
(import sqlite3 :as sql)

(defn- text-file [ops]
  (array/push ops {:db/id (b/root 0) :doc/first (b/part 0)})
  (string/join
    (seq [i :range [0 256]]
      (def prefix (string "0\x00\xffя" i))
      (def chunk (string prefix (string/repeat "x" (- 4096 (length prefix)))))
      (def x @{:db/id (b/part i) :doc/text chunk :part/doc (b/root 0)})
      (when (< i 255) (put x :part/next (b/part (inc i))))
      (array/push ops x)
      chunk)))

(defn- measure [old-run old-scan n files]
  (def path (string n "-" files ".db"))
  (def txt? (zero? n))
  (def ops (b/schema true))
  (def original (if txt? (text-file ops) (b/document ops 0 n)))
  (assert (= (if (> files 1) 8208 1048576) (length original)))
  (for i 1 files (b/document ops i 10))
  (def ids (with [c (d/open path)] ((d/transact c ops) :tempids)))
  (array/clear ops)
  (def r (ids (b/root 0)))
  (def p (ids (b/part (if txt? 0 1))))
  (def attr (if txt? :doc/text :org/value))
  (def attrs (if txt? [:doc/text :part/next] b/fields))
  (def pattern [:db/id ;attrs])
  (def count-parts (if txt? 256 (* 4 n)))
  (def times (if txt? 1000 10000))
  (def a (string "A" (string/slice original 1 4096)))
  (def b (string "B" (string/slice original 1 4096)))
  (defn value-at [i] (if txt? (if (odd? i) a b) (string i)))
  (defn bytes-at [i]
    (if txt?
      (string (value-at i) (string/slice original 4096))
      (let [key (if (= n 10) ":RATING: " ":RATING:    ")]
        (string/replace (string key "04") (string key i) original))))
  (defn triples [db]
    (old-scan db (old-run db '[:find [?p ...] :in ?d :where [?p :part/doc ?d]] {} r) attrs))
  # Row projection exercises the general engine with the same clause and fields.
  (defn general [db]
    (map first (d/q db '[:find (pull ?p ?pattern) :in ?d ?pattern
                         :where [?p :part/doc ?d]] r pattern)))
  (defn selected [db] (b/parts db r pattern))
  (defn render [db read]
    (if (= read triples)
      (b/assemble-triples db r (triples db))
      (b/assemble db r (read db))))
  (def initial (os/stat path :size))
  (def methods {"scan" triples "general" general "selected" selected})
  (var cost nil)
  (with [c (d/open path)]
    (each read (values methods) (assert (= original (render (d/db c) read))))
    (def start (b/ms))
    (for i 1 (inc times)
      (assert ((d/transact c [[:db/add p attr (value-at i)]]) :changed?)))
    (set cost (* 1000 (/ (- (b/ms) start) times))))
  (def final (os/stat path :size))
  (with [c (d/open path)]
    (def db (d/db c))
    (def expected (bytes-at times))
    (assert (not= expected original))
    (def repeats (if (= n 10) 11 5))
    (defn time [f] (b/fmt (b/median repeats f)))
    (defn count-is [xs nitems] (assert (= nitems (length xs))))
    (def members (b/members db r))
    (def missing ((d/db c) :tx-id))
    (print "n=" n " files=" files " bytes=" (length original) " parts=" count-parts
           " initial-KiB=" (/ initial 1024) " growth-KiB=" (/ (- final initial) 1024)
           " update-us=" (b/fmt cost) " ids-ms=" (time |(count-is (b/members db r) count-parts)))
    (print "id-only-ms=" (time |(count-is (d/pull-many db [:db/id] members) count-parts))
           " wildcard-ms=" (time |(count-is (d/pull-many db '[*] members) count-parts))
           " missing-ms=" (time |(assert (nil? (d/pull db [:db/id] missing)))))
    (eachp [name read] methods
      (assert (= (bytes-at 51) (render (d/as-of c :tx 52) read)))
      (def nitems (if (= read triples) (dec (if txt? 512 (* 11 n))) count-parts))
      (print name " fetch-ms=" (time |(count-is (read db) nitems))
             " render-ms=" (time |(assert (= expected (render (d/db c) read))))
             " first-ms=" (b/fmt (b/median 3 |(assert (= original (render (d/as-of c :tx 1) read)))))))
    (assert (= (inc times) (db :tx)))
    (assert (empty? (sql/eval c "PRAGMA foreign_key_check")))
    (assert (= "ok" ((first (sql/eval c "PRAGMA integrity_check")) :integrity_check)))
    (file/flush stdout)))

(defn compare-reads [old-run old-scan]
  (with [c (sql/open ":memory:")]
    (print "Janet " janet/version " SQLite " ((first (sql/eval c "SELECT sqlite_version() AS v")) :v)))
  (each [n files] [[10 100] [10 1000] [0 1] [512 1] [4096 1]]
    (measure old-run old-scan n files)))
