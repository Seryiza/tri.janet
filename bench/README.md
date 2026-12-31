# Pull benchmarks

Run from the repository root after `jpm -l deps`. The comparison needs
Bash, Git with commit `d67d94b` available, tar and a writable temporary
directory. These commands use Linux tmpfs.

```sh
export JANET_PATH="$PWD/jpm_tree/lib" TMPDIR=/dev/shm
janet -w strict bench/tri.janet
for run in 1 2 3
do
  bash bench/pull.sh
done
```

`tri.janet` exercises full and selective indexing, point reads, history,
edits, purge, mixed data, ID batches and reverse joins. It checks for the
SQLite `slot` column to choose the storage format. The comparison below
comes from `pull.sh`, which extracts the baseline library into a temporary
directory. Each case uses one database, one set of IDs and the same
revision for all three readers.

- **Scan** runs the original ID query and `scan` from `d67d94b`, then groups
  triples into parts.
- **General** uses `:find (pull ?p ?pattern)` and unwraps each one-column row.
  Janet selects and deduplicates IDs, then reads attributes in batches.
- **Selected** uses `:find [(pull ?p ?pattern) ...]` with a single condition
  `[?p :part/doc ?doc]`. On the current snapshot SQLite selects matching
  entities and left joins the requested fields. Historical reads use the
  general path. All three readers follow the links from `:doc/first`.

## Current reads

Janet 1.43.1, SQLite 3.53.3, Linux x86-64, AMD Ryzen AI 9 HX 370, tmpfs,
WAL and `synchronous=FULL`. All times below are milliseconds. Each entry is
the median of three runs. Within each run, each read has one warm-up,
then 11 samples for small files, 5 for 1 MiB files or 3 for historical
reads. Garbage collection runs before each timed sample.

The small Org file has 8,208 bytes and 40 parts. Each Org section contains
a heading, property, log entry and body. Text, log entries and layouts have
`:index false`. TXT contains 256 chunks of 4 KiB with NUL, FF and UTF-8.
Each read selects one document by its ID.

ID lookup is measured separately. Fetch includes lookup and returns
triples for scan or structs for pull. Full assembly includes lookup, fetch,
reading the first link, traversing the parts and checking the final bytes.
The columns overlap and should not be added.

| Document | IDs | Scan fetch | General fetch | Selected fetch | Scan full | General full | Selected full |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Org among 100 | 0.127 | 0.509 | 0.565 | 0.339 | 0.641 | 0.603 | 0.403 |
| Org among 1,000 | 0.219 | 0.611 | 0.708 | 0.450 | 0.654 | 0.734 | 0.476 |
| TXT 1 MiB | 0.614 | 3.977 | 4.005 | 2.793 | 4.897 | 4.991 | 3.869 |
| Org 1 MiB, 512 sections | 4.871 | 32.226 | 32.302 | 22.093 | 33.980 | 34.292 | 25.054 |
| Org 1 MiB, 4,096 sections | 46.463 | 293.089 | 423.934 | 208.185 | 362.728 | 443.443 | 224.641 |

The selected query cut full current read time by 21–38% relative to scan.
The general path took 22% longer than scan for the densest file and 12%
longer for a small file among 1,000. Small timings varied across runs.

## History and field selection

The first three columns time full assembly at transaction 1 after the edit
series. The last three measure current reads with known IDs. ID-only and
wildcard use `pull-many` over every part of the target document. Missing
uses `pull` with `[:db/id]` on one absent UUID.

| Document | Scan first | General first | Selected first | ID only | Wildcard | Missing |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Org among 100 | 0.724 | 0.714 | 0.673 | 0.250 | 0.612 | 0.049 |
| Org among 1,000 | 0.720 | 0.910 | 0.809 | 0.390 | 0.802 | 0.121 |
| TXT 1 MiB | 5.378 | 5.533 | 5.486 | 2.325 | 4.581 | 0.063 |
| Org 1 MiB, 512 sections | 36.622 | 36.565 | 37.378 | 20.315 | 41.759 | 0.096 |
| Org 1 MiB, 4,096 sections | 361.190 | 449.913 | 448.093 | 105.618 | 484.929 | 0.112 |

For 16,384 parts the historical collection took 24% longer than scan.
The primary key starts with the attribute. Wildcard and existence checks
seek distinct attribute names in that key. Existence checks stop at the
first visible fact for each ID. Wildcard reads extra fields such as parent
and document references. Explicit patterns cost less here.

## Point writes

Each transaction updates one known part. Org changes the first RATING
property 10,000 times. TXT changes the first byte 1,000 times. The script
checks the exact bytes after import, after reopening at the final revision,
and at transactions 1 and 52. It also checks transaction counts, foreign
keys and SQLite integrity.

| Document | Initial KiB | Growth KiB | Mean µs per edit |
| --- | ---: | ---: | ---: |
| Org among 100 | 2,924 | 1,724 | 78.762 |
| Org among 1,000 | 28,612 | 1,692 | 88.450 |
| TXT 1 MiB | 1,248 | 4,616 | 87.295 |
| Org 1 MiB, 512 sections | 3,348 | 1,696 | 67.799 |
| Org 1 MiB, 4,096 sections | 8,784 | 1,676 | 75.551 |

Each entry is the median across the three runs. Edit latency is the series
mean within a run. File sizes are measured after close. They exclude
temporary WAL traffic. These tmpfs measurements do not estimate SSD
latency or physical bytes written.
