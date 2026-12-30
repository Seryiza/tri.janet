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
  PRIMARY KEY(e,a,added,v)
) STRICT, WITHOUT ROWID;
CREATE INDEX ave ON facts(a,v,e,added);
CREATE UNIQUE INDEX current_eav ON facts(e,a,v) WHERE revoked IS NULL;
CREATE INDEX current_ave ON facts(a,v,e) WHERE revoked IS NULL;
PRAGMA application_id=0x4a444201;`)

(defn open [path]
  (def conn (sql/open path))
  (try
    (do
      (sql/eval conn "PRAGMA busy_timeout=5000; PRAGMA foreign_keys=ON; BEGIN IMMEDIATE")
      (def id ((first (sql/eval conn "PRAGMA application_id")) :application_id))
      (unless (= id 0x4a444201)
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

(defn facts [view attr e v]
  (assert (keyword? attr) "expected a keyword attribute")
  (def args @[(string attr)])
  (var stmt "SELECT e,v FROM facts WHERE a=?")
  (when (not= nil e)
    (array/push args (codec/encode e))
    (set stmt (string stmt " AND e=?")))
  (when (not= nil v)
    (array/push args (codec/encode v))
    (set stmt (string stmt " AND v=?")))
  (if (view :current?)
    (set stmt (string stmt " AND revoked IS NULL"))
    (do
      (array/push args (view :tx) (view :tx))
      (set stmt (string stmt " AND added<=? AND (revoked IS NULL OR revoked>?)"))))
  (seq [row :in (sql/eval (view :conn) stmt args)]
    [(if (nil? e) (codec/decode (row :e)) e) (codec/decode (row :v))]))

(defn lookup [view e a]
  (assert (if (= a :db/schema) (keyword? e) (codec/uuid? e)) "invalid entity id")
  (map |($ 1) (facts view a e nil)))

(defn read-values [source e a]
  (read-view source |(lookup $ e a)))

(defn value [source e a]
  (def xs (read-values source e a))
  (assert (<= (length xs) 1) "expected at most one value")
  (first xs))
