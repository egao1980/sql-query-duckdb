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

;;; ---- DuckDB join kinds: ASOF, ASOF LEFT, POSITIONAL, SEMI, ANTI ----

(defmethod join-type-sql ((dialect duckdb-dialect) type)
  (case type
    (:asof "ASOF JOIN")
    (:asof-left "ASOF LEFT JOIN")
    (:positional "POSITIONAL JOIN")
    (:semi "SEMI JOIN")
    (:anti "ANTI JOIN")
    (otherwise (call-next-method))))

(defun asof-join (table &rest rest)
  "ASOF JOIN TABLE ON eq-conds AND a.t >= b.t (or USING (k, t)) — each left
   row takes the closest right row on the inequality."
  (apply #'make-join :asof table rest))

(defun asof-left-join (table &rest rest)
  "ASOF LEFT JOIN — as ASOF-JOIN, keeping left rows with no match (NULLs)."
  (apply #'make-join :asof-left table rest))

(defun positional-join (table &rest rest)
  "POSITIONAL JOIN TABLE — pairs rows by position (full outer; no ON)."
  (apply #'make-join :positional table rest))

(defun semi-join (table &rest rest)
  "SEMI JOIN — left rows that have a match."
  (apply #'make-join :semi table rest))

(defun anti-join (table &rest rest)
  "ANTI JOIN — left rows with no match (NULL-safe, unlike NOT IN)."
  (apply #'make-join :anti table rest))

;;; ---- PIVOT / UNPIVOT ----
;;;
;;; Simplified statements (usable alone, in a CTE or as a SUBQUERY):
;;;   PIVOT src ON col [IN (…)], … USING agg [AS a], … GROUP BY g, …
;;;   UNPIVOT src ON c, … | (c, …) [AS a], … INTO NAME n VALUE v, …
;;; SQL-standard FROM items:
;;;   src PIVOT (agg [AS a], … FOR col IN (…) … GROUP BY g, …)
;;;   src UNPIVOT [INCLUDE NULLS] (v | (v, …) FOR n IN (c | (c, …) [AS a], …))

(defun %ensure-list (x) (if (listp x) x (list x)))

(defun %emit-list (dialect items stream ctx)
  (loop for (item . rest) on items
        do (emit-sql dialect item stream ctx)
           (when rest (write-string ", " stream))))

(defun %emit-idents (dialect names stream)
  (loop for (n . rest) on names
        do (emit-ident dialect n stream)
           (when rest (write-string ", " stream))))

(defclass pivot-in-node (sql-extension)
  ((column :initarg :column :reader pivot-in-column)
   (values :initarg :values :reader pivot-in-values)))

(defun pivot-in (column &rest values)
  "COLUMN IN (v1, v2, …) — a pivoted column with its value list (an ON item
   of PIVOT, a FOR item of PIVOT-FROM). VALUES are literals."
  (make-instance 'pivot-in-node :column (ensure-expr column)
                                :values (mapcar #'%literal-value values)))

(defmethod emit-sql ((dialect duckdb-dialect) (node pivot-in-node) stream ctx)
  (emit-sql dialect (pivot-in-column node) stream ctx)
  (when (pivot-in-values node)
    (write-string " IN (" stream)
    (%emit-list dialect (pivot-in-values node) stream ctx)
    (write-char #\) stream)))

(defun %pivot-item (x)
  (if (typep x 'sql-node) x (ensure-expr x)))

(defclass pivot-statement (sql-extension sql-statement)
  ((source :initarg :source :reader pivot-source)
   (on :initarg :on :reader pivot-on)
   (using :initarg :using :reader pivot-using)
   (group-by :initarg :group-by :reader pivot-group-by)))

(defun pivot (source &key on using group-by)
  "PIVOT SOURCE ON cols USING aggs GROUP BY cols (DuckDB's simplified form).
   SOURCE: a table name or a SELECT. ON: a column / expression / PIVOT-IN, or
   a list of them. USING: an aggregate or a list (LABEL one to name it).
   GROUP-BY: column names. At least one of ON / USING / GROUP-BY.
   Order or limit the result by selecting FROM (SUBQUERY (PIVOT …))."
  (unless (or on using group-by)
    (error 'sql-query-error :message "PIVOT needs at least one of :ON, :USING, :GROUP-BY"))
  (make-instance 'pivot-statement
                 :source source
                 :on (mapcar #'%pivot-item (%ensure-list on))
                 :using (mapcar #'%pivot-item (%ensure-list using))
                 :group-by (%ensure-list group-by)))

(defun %emit-source (dialect source stream ctx)
  (if (typep source 'sql-statement)
      (progn (write-char #\( stream)
             (emit-sql dialect source stream ctx)
             (write-char #\) stream))
      (emit-from-item dialect source stream ctx)))

(defmethod emit-sql ((dialect duckdb-dialect) (stmt pivot-statement) stream ctx)
  (write-string "PIVOT " stream)
  (%emit-source dialect (pivot-source stmt) stream ctx)
  (when (pivot-on stmt)
    (write-string " ON " stream)
    (%emit-list dialect (pivot-on stmt) stream ctx))
  (when (pivot-using stmt)
    (write-string " USING " stream)
    (%emit-list dialect (pivot-using stmt) stream ctx))
  (when (pivot-group-by stmt)
    (write-string " GROUP BY " stream)
    (%emit-idents dialect (pivot-group-by stmt) stream)))

(defclass pivot-from-node (sql-extension)
  ((source :initarg :source :reader pivot-source)
   (using :initarg :using :reader pivot-using)
   (for :initarg :for :reader pivot-for)
   (group-by :initarg :group-by :reader pivot-group-by)))

(defun pivot-from (source using &key for group-by)
  "SOURCE PIVOT (USING FOR col IN (…) … GROUP BY …) — the SQL-standard form,
   a FROM item. USING: aggregate(s); FOR: PIVOT-IN node(s), each with values."
  (let ((for (%ensure-list for)))
    (unless (and for (every (lambda (f) (and (typep f 'pivot-in-node) (pivot-in-values f))) for))
      (error 'sql-query-error
             :message "PIVOT-FROM :FOR needs PIVOT-IN items with values (FOR col IN (…))"))
    (make-instance 'pivot-from-node
                   :source source
                   :using (mapcar #'%pivot-item (%ensure-list using))
                   :for for
                   :group-by (%ensure-list group-by))))

(defmethod emit-sql ((dialect duckdb-dialect) (node pivot-from-node) stream ctx)
  (%emit-source dialect (pivot-source node) stream ctx)
  (write-string " PIVOT (" stream)
  (%emit-list dialect (pivot-using node) stream ctx)
  (write-string " FOR" stream)
  (dolist (f (pivot-for node))
    (write-char #\Space stream)
    (emit-sql dialect f stream ctx))
  (when (pivot-group-by node)
    (write-string " GROUP BY " stream)
    (%emit-idents dialect (pivot-group-by node) stream))
  (write-char #\) stream))

(defclass unpivot-set-node (sql-extension)
  ((columns :initarg :columns :reader unpivot-set-columns)
   (alias :initarg :alias :reader unpivot-set-alias)))

(defun unpivot-set (columns &optional alias)
  "(c1, c2, …) [AS alias] — one row of several value columns in UNPIVOT."
  (make-instance 'unpivot-set-node :columns (mapcar #'ensure-expr columns) :alias alias))

(defmethod emit-sql ((dialect duckdb-dialect) (node unpivot-set-node) stream ctx)
  (write-char #\( stream)
  (%emit-list dialect (unpivot-set-columns node) stream ctx)
  (write-char #\) stream)
  (when (unpivot-set-alias node)
    (write-string " AS " stream)
    (emit-ident dialect (unpivot-set-alias node) stream)))

(defun columns-of (star)
  "COLUMNS(*[ EXCLUDE …]) — every matching column, e.g. as an UNPIVOT ON item:
   (columns-of (star :exclude '(:id)))."
  (sql-func :columns star))

(defclass unpivot-statement (sql-extension sql-statement)
  ((source :initarg :source :reader unpivot-source)
   (on :initarg :on :reader unpivot-on)
   (name :initarg :name :reader unpivot-name)
   (value :initarg :value :reader unpivot-value)))

(defun unpivot (source &key on (into-name :name) (value :value))
  "UNPIVOT SOURCE ON cols INTO NAME into-name VALUE value. ON: columns,
   UNPIVOT-SET groups or COLUMNS-OF; VALUE: a name or a list (one per set column)."
  (unless on (error 'sql-query-error :message "UNPIVOT needs :ON"))
  (make-instance 'unpivot-statement
                 :source source
                 :on (mapcar #'%pivot-item (%ensure-list on))
                 :name into-name
                 :value (%ensure-list value)))

(defmethod emit-sql ((dialect duckdb-dialect) (stmt unpivot-statement) stream ctx)
  (write-string "UNPIVOT " stream)
  (%emit-source dialect (unpivot-source stmt) stream ctx)
  (write-string " ON " stream)
  (%emit-list dialect (unpivot-on stmt) stream ctx)
  (write-string " INTO NAME " stream)
  (emit-ident dialect (unpivot-name stmt) stream)
  (write-string " VALUE " stream)
  (%emit-idents dialect (unpivot-value stmt) stream))

(defclass unpivot-from-node (sql-extension)
  ((source :initarg :source :reader unpivot-source)
   (value :initarg :value :reader unpivot-value)
   (name :initarg :name :reader unpivot-name)
   (in :initarg :in :reader unpivot-in)
   (include-nulls :initarg :include-nulls :reader unpivot-include-nulls)))

(defun unpivot-from (source value &key for in include-nulls)
  "SOURCE UNPIVOT [INCLUDE NULLS] (VALUE FOR name IN (cols)) — the SQL-standard
   form, a FROM item. VALUE: a name or a list of names; IN: columns,
   UNPIVOT-SET groups or COLUMNS-OF."
  (unless (and for in)
    (error 'sql-query-error :message "UNPIVOT-FROM needs :FOR and :IN"))
  (make-instance 'unpivot-from-node
                 :source source :value (%ensure-list value) :name for
                 :in (mapcar #'%pivot-item (%ensure-list in))
                 :include-nulls include-nulls))

(defmethod emit-sql ((dialect duckdb-dialect) (node unpivot-from-node) stream ctx)
  (%emit-source dialect (unpivot-source node) stream ctx)
  (write-string " UNPIVOT " stream)
  (when (unpivot-include-nulls node) (write-string "INCLUDE NULLS " stream))
  (write-char #\( stream)
  (let ((v (unpivot-value node)))
    (if (rest v)
        (progn (write-char #\( stream) (%emit-idents dialect v stream) (write-char #\) stream))
        (emit-ident dialect (first v) stream)))
  (write-string " FOR " stream)
  (emit-ident dialect (unpivot-name node) stream)
  (write-string " IN (" stream)
  (%emit-list dialect (unpivot-in node) stream ctx)
  (write-string "))" stream))
