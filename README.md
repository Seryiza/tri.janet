# tri.janet

Embedded Datalog for Janet with SQLite storage and historical snapshots.

Add `"https://github.com/Seryiza/tri.janet.git"` to `:dependencies` in
`project.janet` and run `jpm -l deps` (requires a C compiler).

```janet
(import tri)

(with [conn (tri/open ":memory:")]
  (tri/transact conn [{:title "Dune" :page 10}])
  (def book (tri/q conn '[:find ?id . :where [?id :title "Dune"]]))

  (def before (tri/db conn))
  (tri/transact conn [[:db/add book :page 42]])
  (print (tri/value before book :page)) # => 10
  (print (tri/value conn book :page)))  # => 42
```

[More examples](test/tri.janet)
