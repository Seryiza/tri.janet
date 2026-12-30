# tri.janet

An embedded Datalog database for Janet with SQLite storage and historical snapshots.

## Install

Add `tri` to `:dependencies` in your app's `project.janet`.

```janet
(declare-project
  :name "my-app"
  :dependencies ["https://github.com/Seryiza/tri.janet.git"])
```

Run `jpm -l deps` in your app's directory, then `jpm -l janet` to try the examples.
The SQLite binding requires a C compiler.

## Query facts

```janet
(import tri)

(with [conn (tri/open ":memory:")]
  (tri/transact conn [{:name "Ada" :role :admin} {:name "Sam" :role :guest}])
  (print (tri/q conn '[:find ?name .
                       :where [?e :role :admin] [?e :name ?name]]))) # => Ada
```

## Read a snapshot

```janet
(import tri)

(with [conn (tri/open ":memory:")]
  (def tx (tri/transact conn '[{:db/id book :page 10}]))
  (def id ((tx :tempids) 'book))
  (def before (tri/db conn))
  (tri/transact conn [[:db/add id :page 42]])
  (print (tri/value before id :page)) # => 10
  (print (tri/value conn id :page)))  # => 42
```
