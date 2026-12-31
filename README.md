# tri.janet

Embedded Datalog for Janet with SQLite storage and historical snapshots.

Add `"https://github.com/Seryiza/tri.janet.git"` to `:dependencies` in
`project.janet` and run `jpm -l deps` (requires a C compiler).

```janet
(import tri :as d)

(with [conn (d/open ":memory:")]
  (d/transact conn [{:title "Dune" :page 10}])
  (def book (d/q conn '[:find ?id . :where [?id :title "Dune"]]))
  (def before (d/db conn))
  (d/transact conn [[:db/add book :page 42]])
  (assert (= 10 (d/value before book :page)))
  (assert (= {:title "Dune" :page 42} (d/pull conn [:title :page] book))))
```

Pull returns up to 1,000 values per many-valued field per entity.
Use `[[:tag :limit nil]]` for all tags. This limit does not apply to query rows or `d/pull-many` IDs.

[More examples](test/tri.janet) · [Benchmarks](bench/README.md)
