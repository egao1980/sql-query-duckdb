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
           #:copy-to #:copy-from #:duckdb-copy-statement))

(in-package #:sql-query-duckdb)
