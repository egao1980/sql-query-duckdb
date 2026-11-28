(in-package #:sql-query-duckdb)

;;; ---- QUALIFY (filter on window functions, after WINDOW / before ORDER BY) ----

(defclass qualify-clause (sql-extension sql-clause)
  ((expr :initarg :expr :reader qualify-expr)))

(defun qualify (expr)
  "SELECT … QUALIFY expr — keeps rows whose window-function predicate holds."
  (make-instance 'qualify-clause :expr (ensure-expr expr)))

(defmethod emit-select-extras ((dialect duckdb-dialect) stmt stream ctx)
  (let ((q (find-if (lambda (c) (typep c 'qualify-clause)) (statement-clauses stmt))))
    (when q
      (write-string " QUALIFY " stream)
      (emit-sql dialect (qualify-expr q) stream ctx))))

;;; ---- * EXCLUDE (…) REPLACE (expr AS col, …) ----

(defclass star-node (sql-extension)
  ((qualifier :initarg :qualifier :reader star-qualifier :initform nil)
   (exclude :initarg :exclude :reader star-exclude :initform nil)
   (replace :initarg :replace :reader star-replace :initform nil
            :documentation "List of (expr column).")))

(defun star (&key of exclude replace)
  "* (or OF.*) with DuckDB's EXCLUDE (cols) and REPLACE ((expr col) …)."
  (make-instance 'star-node
                 :qualifier of
                 :exclude (if (listp exclude) exclude (list exclude))
                 :replace (mapcar (lambda (r) (list (ensure-expr (first r)) (second r))) replace)))

(defmethod emit-sql ((dialect duckdb-dialect) (node star-node) stream ctx)
  (when (star-qualifier node)
    (emit-ident dialect (star-qualifier node) stream)
    (write-char #\. stream))
  (write-char #\* stream)
  (when (star-exclude node)
    (write-string " EXCLUDE (" stream)
    (loop for (c . rest) on (star-exclude node)
          do (emit-ident dialect c stream)
             (when rest (write-string ", " stream)))
    (write-char #\) stream))
  (when (star-replace node)
    (write-string " REPLACE (" stream)
    (loop for ((expr col) . rest) on (star-replace node)
          do (emit-sql dialect expr stream ctx)
             (write-string " AS " stream)
             (emit-ident dialect col stream)
             (when rest (write-string ", " stream)))
    (write-char #\) stream)))

;;; ---- [list] and {'struct': literals} ----

(defclass list-lit-node (sql-extension)
  ((items :initarg :items :reader list-lit-items)))

(defun list-lit (&rest items)
  "[e1, e2, …] — a DuckDB LIST value."
  (make-instance 'list-lit-node :items (mapcar #'ensure-expr items)))

(defmethod emit-sql ((dialect duckdb-dialect) (node list-lit-node) stream ctx)
  (write-char #\[ stream)
  (loop for (item . rest) on (list-lit-items node)
        do (emit-sql dialect item stream ctx)
           (when rest (write-string ", " stream)))
  (write-char #\] stream))

(defclass struct-lit-node (sql-extension)
  ((fields :initarg :fields :reader struct-lit-fields :documentation "List of (name . expr).")))

(defun struct-lit (&rest plist)
  "{'name': value, …} — a DuckDB STRUCT value. PLIST is name value …"
  (make-instance 'struct-lit-node
                 :fields (loop for (k v) on plist by #'cddr
                               collect (cons (ident-string k) (ensure-expr v)))))

(defmethod emit-sql ((dialect duckdb-dialect) (node struct-lit-node) stream ctx)
  (write-char #\{ stream)
  (loop for ((name . expr) . rest) on (struct-lit-fields node)
        do (emit-sql-literal dialect name stream)
           (write-string ": " stream)
           (emit-sql dialect expr stream ctx)
           (when rest (write-string ", " stream)))
  (write-char #\} stream))

;;; ---- Table functions with named options: read_parquet('p', hive_partitioning = true) ----

(defclass table-function-node (sql-extension)
  ((name :initarg :name :reader table-function-name)
   (args :initarg :args :reader table-function-args)
   (options :initarg :options :reader table-function-options :documentation "Plist.")))

(defun %value-node (v)
  "A list of Lisp values becomes a LIST literal ['a', 'b']; nodes pass through."
  (cond ((typep v 'sql-node) v)
        ((and (consp v) (every (lambda (x) (not (typep x 'sql-node))) v))
         (apply #'list-lit v))
        (t (ensure-expr v))))

(defun %literal-value (v)
  (cond ((typep v 'sql-node) v)
        ((consp v) (apply #'list-lit (mapcar #'lit v)))
        (t (lit v))))

(defun table-function (name args &rest options)
  "NAME(arg, …, key = value, …). Args and option values are inlined literals
   (strings, numbers, T / :FALSE, lists); keys become snake_case."
  (make-instance 'table-function-node
                 :name name
                 :args (mapcar #'%literal-value (if (listp args) args (list args)))
                 :options (loop for (k v) on options by #'cddr
                                collect k collect (%literal-value v))))

(defun %snake (key)
  (substitute #\_ #\- (string-downcase (if (symbolp key) (symbol-name key) key))))

(defmethod emit-sql ((dialect duckdb-dialect) (node table-function-node) stream ctx)
  (write-string (%snake (table-function-name node)) stream)
  (write-char #\( stream)
  (let ((first t))
    (dolist (a (table-function-args node))
      (unless first (write-string ", " stream))
      (setf first nil)
      (emit-sql dialect a stream ctx))
    (loop for (k v) on (table-function-options node) by #'cddr
          do (unless first (write-string ", " stream))
             (setf first nil)
             (write-string (%snake k) stream)
             (write-string " = " stream)
             (emit-sql dialect v stream ctx)))
  (write-char #\) stream))

(defun read-parquet (paths &rest options &key &allow-other-keys)
  "read_parquet(path | [paths], :hive-partitioning t, :union-by-name t, …) — use in FROM."
  (apply #'table-function :read-parquet (list paths) options))

(defun read-csv (paths &rest options &key &allow-other-keys)
  "read_csv(path | [paths], :header t, :delim \",\", :columns …) — use in FROM."
  (apply #'table-function :read-csv (list paths) options))

(defun read-json (paths &rest options &key &allow-other-keys)
  "read_json(path | [paths], :format \"newline_delimited\", …) — use in FROM."
  (apply #'table-function :read-json (list paths) options))

;;; ---- COPY table|(query) TO 'file' (opts) / COPY table FROM 'file' (opts) ----

(defclass duckdb-copy-statement (sql-extension sql-statement)
  ((source :initarg :source :reader copy-source :documentation "Table name or a SELECT.")
   (direction :initarg :direction :reader copy-direction)
   (path :initarg :path :reader copy-path)
   (columns :initarg :columns :reader copy-columns :initform nil)
   (options :initarg :options :reader copy-options :documentation "Plist.")))

(defun copy-to (source path &rest options &key &allow-other-keys)
  "COPY SOURCE TO 'PATH' (FORMAT parquet, COMPRESSION zstd, …). SOURCE is a
   table name or a SELECT statement. :FORMAT :PARTITION-BY (cols) … become
   the option list."
  (make-instance 'duckdb-copy-statement :source source :direction :to :path path
                                        :options options))

(defun copy-from (table path &rest options &key columns &allow-other-keys)
  "COPY TABLE [(COLUMNS)] FROM 'PATH' (FORMAT csv, HEADER, …)."
  (let ((options (copy-list options)))
    (remf options :columns)
    (make-instance 'duckdb-copy-statement :source table :direction :from :path path
                                          :columns columns :options options)))

(defun %emit-copy-option (dialect key value stream ctx)
  (write-string (string-upcase (%snake key)) stream)
  (cond
    ((eq value t))
    ((member value '(nil :false)) (write-string " false" stream))
    ((and (keywordp value) (not (eq value :null)))
     (write-char #\Space stream)
     (write-string (%snake value) stream))
    ((and (consp value) (not (typep value 'sql-node)))
     ;; PARTITION_BY (a, b)
     (write-string " (" stream)
     (loop for (c . rest) on value
           do (emit-ident dialect c stream)
              (when rest (write-string ", " stream)))
     (write-char #\) stream))
    (t (write-char #\Space stream)
       (emit-sql dialect (if (typep value 'sql-node) value (lit value)) stream ctx))))

(defmethod emit-sql ((dialect duckdb-dialect) (stmt duckdb-copy-statement) stream ctx)
  (write-string "COPY " stream)
  (let ((source (copy-source stmt)))
    (if (typep source 'sql-statement)
        (progn (write-char #\( stream)
               (emit-sql dialect source stream ctx)
               (write-char #\) stream))
        (emit-ident dialect source stream)))
  (when (copy-columns stmt)
    (write-string " (" stream)
    (loop for (c . rest) on (copy-columns stmt)
          do (emit-ident dialect c stream)
             (when rest (write-string ", " stream)))
    (write-char #\) stream))
  (write-string (if (eq (copy-direction stmt) :to) " TO " " FROM ") stream)
  (emit-sql-literal dialect (copy-path stmt) stream)
  (when (copy-options stmt)
    (write-string " (" stream)
    (loop for (k v . rest) on (copy-options stmt) by #'cddr
          do (%emit-copy-option dialect k v stream ctx)
             (when rest (write-string ", " stream)))
    (write-char #\) stream)))
