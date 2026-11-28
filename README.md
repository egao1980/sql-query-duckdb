# sql-query-duckdb

[sql-query](https://github.com/egao1980/sql-query) dialect for DuckDB, on the
PostgreSQL dialect (`$n` params, RETURNING, DISTINCT ON, ON CONFLICT, CTEs,
windows). Registered as `:duckdb`, so `execute-query` on a
[sql-backend-duckdb](https://github.com/egao1980/sql-backend-duckdb) connection
picks it. Tracks [egao1980/cl-stack#477](https://github.com/egao1980/cl-stack/issues/477).

```lisp
(asdf:load-system "sql-backend-duckdb")
(asdf:load-system "sql-query-duckdb")
(use-package '(:sql-query :sql-query-duckdb))

(sql-protocol:with-connection (c :driver :duckdb)
  ;; latest reading per sensor, straight from partitioned Parquet
  (fetch-all-query c
    (select (columns (star :exclude '(:raw)))
            (from (read-parquet "readings/*/*.parquet" :hive-partitioning t))
            (qualify (:= (sql-raw "row_number() OVER (PARTITION BY sensor ORDER BY ts DESC)") 1))
            (order-by :sensor)))
  ;; price in force at each trade
  (fetch-all-query c
    (select (columns :t.symbol :t.ts :p.price)
            (from :trades :t)
            (asof-join :prices :p (on (sql-and (:= :t.symbol :p.symbol) (:>= :t.ts :p.ts))))))
  ;; one column per year
  (fetch-all-query c (pivot :cities :on :year :using (sql-func :sum :population) :group-by :country))
  (execute-query c (copy-to (select (columns :sensor (label (count :*) :n))
                                    (from :readings) (group-by :sensor))
                            "counts.parquet" :format :parquet :compression :zstd)))
```

| | |
|--|--|
| `qualify` | `QUALIFY expr` (between WINDOW and ORDER BY) |
| `star` | `[t.]* EXCLUDE (…) REPLACE (expr AS c, …)` |
| `list-lit` / `struct-lit` | `[1, 2]` / `{'a': 1}` |
| `table-function`, `read-parquet` / `read-csv` / `read-json` | `name(args, key = value)`; list of paths → `['a', 'b']` |
| `copy-to` / `copy-from` | `COPY t\|(query) TO 'f' (FORMAT parquet, PARTITION_BY (d))` / `COPY t (cols) FROM 'f' (…)` |
| types | `:hugeint` `:ubigint` … `:uuid` `:json` `(:list T)` `(:array T n)` `(:struct (name T) …)` `(:map K V)` `(:decimal p s)` |
| `:autoincrement t` | `CREATE SEQUENCE IF NOT EXISTS t_c_seq; … DEFAULT nextval('t_c_seq')` — several statements: run without params |
| `asof-join` / `asof-left-join` | `ASOF [LEFT] JOIN p ON t.k = p.k AND t.ts >= p.ts` (or `USING (k, ts)`) |
| `positional-join` / `semi-join` / `anti-join` | `POSITIONAL JOIN t` / `SEMI JOIN t USING (…)` / `ANTI JOIN …` |
| `pivot`, `pivot-in` | `PIVOT src ON col [IN (…)], … USING agg [AS a], … GROUP BY g` — a statement; wrap in `subquery` to order or join it |
| `pivot-from` | FROM item `src PIVOT (agg FOR col IN (…) … GROUP BY g)` (SQL standard) |
| `unpivot`, `unpivot-set`, `columns-of` | `UNPIVOT src ON c, … \| (c, …) AS a \| COLUMNS(* EXCLUDE …) INTO NAME n VALUE v, …` |
| `unpivot-from` | FROM item `src UNPIVOT [INCLUDE NULLS] (v FOR n IN (…))` |

`FOR UPDATE` / `SERIAL` signal `sql-query-error` (DuckDB has neither).

Tests compile every construct and run it on DuckDB through `sql-backend-duckdb`.

## License

MIT
