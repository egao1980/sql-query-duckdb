(defpackage #:sql-query-duckdb
  (:use #:cl #:sql-query)
  (:shadowing-import-from #:sql-query #:count #:union)
  (:export #:duckdb-dialect
           #:make-duckdb-dialect
           #:use-duckdb-dialect
           ;; SELECT
           #:qualify #:qualify-clause
           #:star #:star-node
           ;; literals
           #:list-lit #:struct-lit
           ;; table functions
           #:table-function #:table-function-node
           #:read-parquet #:read-csv #:read-json
           ;; COPY
           #:copy-to #:copy-from #:duckdb-copy-statement
           ;; joins
           #:asof-join #:asof-left-join #:positional-join #:semi-join #:anti-join
           ;; PIVOT / UNPIVOT
           #:pivot #:pivot-in #:pivot-from #:pivot-statement #:pivot-from-node #:pivot-in-node
           #:unpivot #:unpivot-set #:unpivot-from #:columns-of
           #:unpivot-statement #:unpivot-from-node #:unpivot-set-node))

(in-package #:sql-query-duckdb)
