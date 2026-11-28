(in-package #:sql-query-duckdb/tests)

(deftest registered-for-the-driver
  (ok (typep (gethash :duckdb *sql-dialect-registry*) 'duckdb-dialect))
  (sql-protocol:with-connection (c :driver :duckdb)
    (ok (typep (dialect-for-connection c) 'duckdb-dialect) "picked from connection-driver")))

(deftest dollar-params-and-literals
  (let ((stmt (select (columns :id) (from :t) (where (:= :id (bindparam :id 7))))))
    (ok (search "\"id\" = $1" (%sql stmt)))
    (ok (equal '(7) (%params stmt)))))

(deftest types
  (let ((sql (%sql (create-table :t
                     (column :a :type :text)
                     (column :b :type :double)
                     (column :c :type :blob)
                     (column :d :type :hugeint)
                     (column :e :type '(:list :integer))
                     (column :f :type '(:array :double 3))
                     (column :g :type '(:struct (:x :integer) (:y :text)))
                     (column :h :type '(:map :text :integer))
                     (column :i :type '(:decimal 18 3))
                     (column :j :type :uuid)))))
    (dolist (frag '("\"a\" VARCHAR" "\"b\" DOUBLE" "\"c\" BLOB" "\"d\" HUGEINT" "\"e\" INTEGER[]"
                    "\"f\" DOUBLE[3]" "\"g\" STRUCT(\"x\" INTEGER, \"y\" VARCHAR)"
                    "\"h\" MAP(VARCHAR, INTEGER)" "\"i\" DECIMAL(18, 3)" "\"j\" UUID"))
      (ok (search frag sql) frag))))

(deftest autoincrement-uses-a-sequence
  (let ((sql (%sql (create-table :users
                     (column :id :type :integer :primary-key t :autoincrement t)
                     (column :name :type :text)))))
    (ok (search "CREATE SEQUENCE IF NOT EXISTS \"users_id_seq\"; CREATE TABLE \"users\"" sql) sql)
    (ok (search "\"id\" INTEGER PRIMARY KEY DEFAULT nextval('users_id_seq')" sql) sql)
    (ng (search "SERIAL" sql))))

(deftest qualify-clause
  (let ((sql (%sql (select (columns :id :v)
                           (from :t)
                           (qualify (:= (sql-raw "row_number() OVER (PARTITION BY id ORDER BY v DESC)") 1))
                           (order-by :id)))))
    (ok (search "FROM \"t\" QUALIFY (row_number() OVER (PARTITION BY id ORDER BY v DESC) = 1) ORDER BY \"id\"" sql)
        sql)))

(deftest star-exclude-replace
  (ok (search "SELECT * EXCLUDE (\"secret\") FROM"
              (%sql (select (columns (star :exclude '(:secret))) (from :t)))))
  (ok (search "SELECT \"u\".* REPLACE (upper(\"name\") AS \"name\")"
              (%sql (select (columns (star :of :u :replace (list (list (sql-func :upper :name) :name))))
                            (from :users "u"))))))

(deftest literals
  (ok (search "SELECT [1, 2, 3]" (%sql (select (columns (list-lit 1 2 3))))))
  (ok (search "{'a': 1, 'b': 'x'}" (%sql (select (columns (struct-lit :a 1 :b "x")))))))

(deftest table-functions
  (ok (search "FROM read_parquet('data/*.parquet', hive_partitioning = TRUE) AS \"p\""
              (%sql (select (columns :*) (from (read-parquet "data/*.parquet" :hive-partitioning t) "p"))))
      "named option, boolean")
  (ok (search "read_csv(['a.csv', 'b.csv'], header = TRUE, delim = ';')"
              (%sql (select (columns :*) (from (read-csv '("a.csv" "b.csv") :header t :delim ";")))))
      "list of paths"))

(deftest copy
  (ok (equal "COPY \"events\" TO 'out.parquet' (FORMAT parquet, COMPRESSION zstd)"
             (%sql (copy-to :events "out.parquet" :format :parquet :compression :zstd))))
  (ok (equal "COPY (SELECT \"id\" FROM \"events\") TO 'out' (FORMAT parquet, PARTITION_BY (\"day\"))"
             (%sql (copy-to (select (columns :id) (from :events)) "out"
                            :format :parquet :partition-by '(:day)))))
  (ok (equal "COPY \"t\" (\"a\", \"b\") FROM 'in.csv' (FORMAT csv, HEADER)"
             (%sql (copy-from :t "in.csv" :columns '(:a :b) :format :csv :header t)))))

(deftest no-row-locks
  (ok (signals (%sql (select (columns :id) (from :t) (for-update))) 'sql-query-error)))
