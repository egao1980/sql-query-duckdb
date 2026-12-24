(defsystem "sql-query-duckdb"
  :version "0.2.0"
  :description "sql-query dialect backend — DuckDB (on the PostgreSQL dialect)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "sql-query" "0.2.4") "sql-query-postgres")
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "dialect")
               (:file "vendor"))
  :in-order-to ((test-op (test-op "sql-query-duckdb/tests"))))

(defsystem "sql-query-duckdb/tests"
  :depends-on ("sql-query-duckdb" "sql-backend-duckdb"
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "compile-test")
               (:file "live-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
