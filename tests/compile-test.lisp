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

(deftest duckdb-joins
  (ok (search "FROM \"trades\" AS \"t\" ASOF JOIN \"prices\" AS \"p\" ON ((\"t\".\"symbol\" = \"p\".\"symbol\") AND (\"t\".\"ts\" >= \"p\".\"ts\"))"
              (%sql (select (columns :*) (from :trades :t)
                            (asof-join :prices :p (on (sql-and (:= :t.symbol :p.symbol)
                                                               (:>= :t.ts :p.ts))))))))
  (ok (search "ASOF LEFT JOIN \"prices\" USING (\"symbol\", \"ts\")"
              (%sql (select (columns :*) (from :trades) (asof-left-join :prices (using :symbol :ts))))))
  (ok (search "FROM \"a\" POSITIONAL JOIN \"b\""
              (%sql (select (columns :*) (from :a) (positional-join :b)))))
  (ok (search "SEMI JOIN \"b\" USING (\"id\")" (%sql (select (columns :*) (from :a) (semi-join :b (using :id))))))
  (ok (search "ANTI JOIN \"b\" USING (\"id\")" (%sql (select (columns :*) (from :a) (anti-join :b (using :id)))))))

(deftest pivot-statement
  (ok (equal "PIVOT \"cities\" ON \"year\" USING sum(\"population\")"
             (%sql (pivot :cities :on :year :using (sql-func :sum :population)))))
  (ok (equal "PIVOT \"cities\" ON \"year\" IN (2000, 2010) USING sum(\"population\") AS \"total\", max(\"population\") AS \"max\" GROUP BY \"country\""
             (%sql (pivot :cities :on (pivot-in :year 2000 2010)
                                  :using (list (label (sql-func :sum :population) :total)
                                               (label (sql-func :max :population) :max))
                                  :group-by :country))))
  (ok (equal "PIVOT (SELECT * FROM \"cities\" WHERE (\"year\" > 2000)) ON \"country\", \"name\" GROUP BY \"year\""
             (%sql (pivot (select (columns :*) (from :cities) (where (:> :year 2000)))
                          :on '(:country :name) :group-by :year))))
  (ok (search "FROM (PIVOT \"cities\" ON \"year\" USING sum(\"population\")) AS \"p\" ORDER BY"
              (%sql (select (columns :*)
                            (from (subquery (pivot :cities :on :year :using (sql-func :sum :population)) :p))
                            (order-by :country))))
      "as a subquery")
  (ok (signals (pivot :cities) 'sql-query-error)))

(deftest pivot-from-standard
  (ok (search "FROM \"cities\" PIVOT (sum(\"population\") AS \"total\" FOR \"year\" IN (2000, 2010) \"country\" IN ('NL', 'US') GROUP BY \"name\")"
              (%sql (select (columns :*)
                            (from (pivot-from :cities (label (sql-func :sum :population) :total)
                                              :for (list (pivot-in :year 2000 2010)
                                                         (pivot-in :country "NL" "US"))
                                              :group-by :name))))))
  (ok (signals (pivot-from :cities (sql-func :sum :x) :for (list (pivot-in :year))) 'sql-query-error)
      "FOR items need values"))

(deftest unpivot-forms
  (ok (equal "UNPIVOT \"monthly_sales\" ON \"jan\", \"feb\" INTO NAME \"month\" VALUE \"sales\""
             (%sql (unpivot :monthly_sales :on '(:jan :feb) :into-name :month :value :sales))))
  (ok (equal "UNPIVOT \"monthly_sales\" ON columns(* EXCLUDE (\"empid\", \"dept\")) INTO NAME \"month\" VALUE \"sales\""
             (%sql (unpivot :monthly_sales :on (columns-of (star :exclude '(:empid :dept)))
                                           :into-name :month :value :sales))))
  (ok (search "ON (\"jan\", \"feb\") AS \"h1\", (\"mar\", \"apr\") AS \"h2\" INTO NAME \"half\" VALUE \"m1\", \"m2\""
              (%sql (unpivot :s :on (list (unpivot-set '(:jan :feb) :h1) (unpivot-set '(:mar :apr) :h2))
                                :into-name :half :value '(:m1 :m2)))))
  (ok (search "FROM \"monthly_sales\" UNPIVOT INCLUDE NULLS (\"sales\" FOR \"month\" IN (\"jan\", \"feb\"))"
              (%sql (select (columns :*)
                            (from (unpivot-from :monthly_sales :sales :for :month :in '(:jan :feb)
                                                                      :include-nulls t))))))
  (ok (search "UNPIVOT ((\"m1\", \"m2\") FOR \"half\" IN ((\"jan\", \"feb\") AS \"h1\"))"
              (%sql (select (columns :*)
                            (from (unpivot-from :s '(:m1 :m2) :for :half
                                                :in (unpivot-set '(:jan :feb) :h1))))))))
