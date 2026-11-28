(in-package #:sql-query-duckdb/tests)

;;; The generated SQL, run on DuckDB through sql-backend-duckdb.

(deftest live-autoincrement-and-upsert
  (with-duck (c)
    (execute-query c (create-table :users
                       (column :id :type :integer :primary-key t :autoincrement t)
                       (column :name :type :text :unique t)))
    (execute-query c (insert-into :users (columns :name) (sql-values "ada")))
    (execute-query c (insert-into :users (columns :name) (sql-values "grace")))
    (ok (equal '((:id 1 :name "ada") (:id 2 :name "grace"))
               (rows-of c (select (columns :id :name) (from :users) (order-by :id)))))
    (execute-query c (insert-into :users (columns :name) (sql-values "ada")
                                  (sql-query-postgres:on-conflict :target :name)))
    (ok (equal '((:n 2)) (rows-of c (select (columns (label (count :*) :n)) (from :users))))
        "ON CONFLICT DO NOTHING (inherited from postgres)")))

(deftest live-qualify-and-star
  (with-duck (c)
    (sql-protocol:execute c "CREATE TABLE t AS SELECT * FROM (VALUES (1, 10, 's1'), (1, 20, 's2'), (2, 5, 's3')) v(id, v, secret)")
    (ok (equal '((:id 1 :v 20) (:id 2 :v 5))
               (rows-of c (select (columns (star :exclude '(:secret)))
                              (from :t)
                              (qualify (:= (sql-raw "row_number() OVER (PARTITION BY id ORDER BY v DESC)") 1))
                              (order-by :id)))))))

(deftest live-parquet-round-trip
  (let ((path (uiop:native-namestring
               (merge-pathnames (format nil "sql-query-duckdb-~36r.parquet" (random (expt 36 6) (make-random-state t)))
                                (uiop:temporary-directory)))))
    (unwind-protect
         (with-duck (c)
           (execute-query c (copy-to (select (columns (label (sql-raw "range") :i) (label (sql-raw "range % 2") :odd))
                                             (from (table-function :range '(10))))
                                     path :format :parquet))
           (ok (equal '((:odd 0 :n 5) (:odd 1 :n 5))
                      (rows-of c (select (columns :odd (label (count :*) :n))
                                     (from (read-parquet path))
                                     (group-by :odd)
                                     (order-by :odd))))))
      (uiop:delete-file-if-exists path))))

(deftest live-nested-literals-and-params
  (with-duck (c)
    (ok (equal '((:l (1 2 3) :s (("a" . 1) ("b" . "x")) :p 42))
               (rows-of c (select (columns (label (list-lit 1 2 3) :l)
                                       (label (struct-lit :a 1 :b "x") :s)
                                       (label (sql-cast (bindparam :p 42) :integer) :p))))))))
