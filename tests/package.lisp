(defpackage #:sql-query-duckdb/tests
  (:use #:cl #:rove #:sql-query #:sql-query-duckdb)
  (:shadowing-import-from #:sql-query #:count #:union))
(in-package #:sql-query-duckdb/tests)

(defun %sql (stmt)
  (nth-value 0 (compile-sql stmt :dialect (make-duckdb-dialect))))

(defun %params (stmt)
  (nth-value 1 (compile-sql stmt :dialect (make-duckdb-dialect))))

(defmacro with-duck ((var) &body body)
  `(sql-protocol:with-connection (,var :driver :duckdb) ,@body))

(defun rows-of (conn stmt)
  "Execute STMT through the dialect sql-query picks for CONN; fetch all rows."
  (fetch-all-query conn stmt))
