(in-package #:sql-query-duckdb)

;;; DuckDB speaks PostgreSQL's SQL closely enough to inherit the postgres
;;; dialect: $n parameters, RETURNING, DISTINCT ON, ON CONFLICT, CTEs,
;;; window functions. Differences live here.

(defclass duckdb-dialect (sql-query-postgres:postgres-dialect) ())

(defun make-duckdb-dialect ()
  (make-instance 'duckdb-dialect))

(defun %type (spec)
  (let ((d (make-duckdb-dialect)))
    (dialect-type-sql d spec)))

(defmethod dialect-type-sql ((dialect duckdb-dialect) type-spec)
  (cond
    ((keywordp type-spec)
     (case type-spec
       ((:text :string) "VARCHAR")
       ((:double) "DOUBLE")
       ((:float :real) "FLOAT")
       ((:blob :bytea :binary) "BLOB")
       ((:tinyint) "TINYINT")
       ((:utinyint) "UTINYINT")
       ((:usmallint) "USMALLINT")
       ((:uinteger) "UINTEGER")
       ((:ubigint) "UBIGINT")
       ((:hugeint) "HUGEINT")
       ((:uhugeint) "UHUGEINT")
       ((:uuid) "UUID")
       ((:json) "JSON")
       ((:interval) "INTERVAL")
       ((:serial) (error 'sql-query-error
                         :message "DuckDB has no SERIAL; use :autoincrement t (a sequence)"))
       (otherwise (call-next-method))))
    ((consp type-spec)
     (case (first type-spec)
       ;; (:list :integer) → INTEGER[]
       (:list (format nil "~a[]" (dialect-type-sql dialect (second type-spec))))
       ;; (:struct (:a :integer) (:b :text)) → STRUCT("a" INTEGER, "b" VARCHAR)
       (:struct (format nil "STRUCT(~{~a~^, ~})"
                        (loop for (name type) in (rest type-spec)
                              collect (format nil "~a ~a"
                                              (with-output-to-string (s) (emit-ident dialect name s))
                                              (dialect-type-sql dialect type)))))
       ;; (:map :text :integer) → MAP(VARCHAR, INTEGER)
       (:map (format nil "MAP(~a, ~a)" (dialect-type-sql dialect (second type-spec))
                     (dialect-type-sql dialect (third type-spec))))
       ;; (:decimal 18 3)
       ((:decimal :numeric)
        (if (rest type-spec)
            (format nil "DECIMAL(~{~d~^, ~})" (rest type-spec))
            "DECIMAL"))
       (otherwise (call-next-method))))
    (t (call-next-method))))

;;; AUTOINCREMENT: DuckDB has no SERIAL / IDENTITY. The column takes
;;; DEFAULT nextval('<table>_<column>_seq') and CREATE TABLE is preceded by
;;; CREATE SEQUENCE IF NOT EXISTS (one SQL string, several statements:
;;; run it without parameters).

(defvar *create-table* nil "Table name while its CREATE TABLE is emitted.")

(defun %sequence-name (table column)
  (format nil "~a_~a_seq" (ident-string table) (ident-string column)))

(defmethod emit-sql ((dialect duckdb-dialect) (stmt create-table-statement) stream ctx)
  (dolist (col (create-table-columns stmt))
    (when (and (typep col 'column-def) (column-def-autoincrement col))
      (write-string "CREATE SEQUENCE IF NOT EXISTS " stream)
      (emit-ident dialect (%sequence-name (create-table-table stmt) (column-def-name col)) stream)
      (write-string "; " stream)))
  (let ((*create-table* (create-table-table stmt)))
    (call-next-method)))

(defmethod emit-column-def ((dialect duckdb-dialect) col stream ctx)
  (if (column-def-autoincrement col)
      (progn
        (emit-ident dialect (column-def-name col) stream)
        (write-char #\Space stream)
        (write-string (dialect-type-sql dialect (or (column-def-type col) :bigint)) stream)
        (when (column-def-primary-key col) (write-string " PRIMARY KEY" stream))
        (write-string " DEFAULT nextval(" stream)
        (emit-sql-literal dialect (%sequence-name (or *create-table*
                                                      (error 'sql-query-error
                                                             :message "autoincrement column outside CREATE TABLE"))
                                                  (column-def-name col))
                          stream)
        (write-char #\) stream)
        (when (column-def-not-null col) (write-string " NOT NULL" stream))
        (when (column-def-unique col) (write-string " UNIQUE" stream)))
      (call-next-method)))

(defmethod initialize-instance :after ((dialect duckdb-dialect) &key)
  ;; Runs after the postgres :after that seeds PG types; registered types
  ;; outrank DIALECT-TYPE-SQL methods, so ARRAY is re-registered here.
  (register-sql-type :array dialect
    :sql (lambda (d spec)
           ;; (:array :double) → DOUBLE[]; (:array :double 3) → DOUBLE[3] (fixed size)
           (format nil "~a[~@[~d~]]" (dialect-type-sql d (or (second spec) :text)) (third spec)))))

(defmethod emit-for-update ((dialect duckdb-dialect) clause stream ctx)
  (declare (ignore clause stream ctx))
  (error 'sql-query-error :message "DuckDB has no row locks (FOR UPDATE / FOR SHARE)"))

(defun use-duckdb-dialect ()
  "Register :duckdb (the sql-protocol driver keyword) → DUCKDB-DIALECT."
  (let ((d (make-duckdb-dialect)))
    (register-sql-dialect :duckdb d)
    d))

(use-duckdb-dialect)
