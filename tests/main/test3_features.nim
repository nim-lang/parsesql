discard """
  matrix: "--mm:refc; --mm:orc"
  targets: "c js"
"""
import ../../src/parsesql
import std/[unittest]

template rejects(driver: SqlDriver, q: string) =
  var failed = false
  try:
    discard parseSql(q, sqlDriver = driver)
  except SqlParseError:
    failed = true
  check failed

suite "expressions and select":
  test "ilike pg only":
    check $parseSql("SELECT * FROM t WHERE x ILIKE 'a%'", sqlDriver = pgsql) ==
      "select * from t where x ilike 'a%';"
    rejects(mysql, "SELECT * FROM t WHERE x ILIKE 'a%'")
  test "case / cast / exists":
    check $parseSql("SELECT CASE WHEN a=1 THEN 2 ELSE 3 END FROM t",
        sqlDriver = generic) ==
      "select case when a = 1 then 2 else 3 end from t;"
    check $parseSql("SELECT CAST(a AS INT) FROM t", sqlDriver = generic) ==
      "select cast(a as INT) from t;"
    check $parseSql("SELECT * FROM t WHERE EXISTS (SELECT 1 FROM u)",
        sqlDriver = generic) ==
      "select * from t where exists((select 1 from u));"
  test "with / union":
    check $parseSql("WITH c AS (SELECT 1) SELECT * FROM c",
        sqlDriver = generic) ==
      "with c as(select 1) select * from c;"
    check $parseSql("SELECT a FROM t UNION ALL SELECT a FROM u",
        sqlDriver = generic) ==
      "select a from t union all select a from u;"
    check $parseSql("SELECT a FROM t INTERSECT SELECT a FROM u",
        sqlDriver = generic) ==
      "select a from t intersect select a from u;"
  test "distinct on + fetch pg only":
    check $parseSql("SELECT DISTINCT ON (a) a, b FROM t", sqlDriver = pgsql) ==
      "select distinct on (a ) a, b from t;"
    rejects(mysql, "SELECT DISTINCT ON (a) a FROM t")
    check $parseSql("SELECT a FROM t ORDER BY a FETCH FIRST 5 ROWS ONLY",
        sqlDriver = pgsql) ==
      "select a from t order by a fetch first 5 rows only;"
    rejects(mysql, "SELECT a FROM t FETCH FIRST 5 ROWS ONLY")
  test "limit comma strictness":
    check $parseSql("SELECT a FROM t LIMIT 5, 10", sqlDriver = mysql) ==
      "select a from t limit 5, 10;"
    check $parseSql("SELECT a FROM t LIMIT 5, 10", sqlDriver = sqlite) ==
      "select a from t limit 5, 10;"
    rejects(pgsql, "SELECT a FROM t LIMIT 5, 10")
  test "window pg/sqlite only":
    check $parseSql(
      "SELECT row_number() OVER (PARTITION BY a ORDER BY b) FROM t",
      sqlDriver = pgsql) ==
      "select row_number() over(\"partition by\", a, \"order by\", b) from t;"
    rejects(mysql, "SELECT row_number() OVER (PARTITION BY a) FROM t")

suite "dml":
  test "returning pg/sqlite only":
    check $parseSql("SELECT a FROM t RETURNING a", sqlDriver = pgsql) ==
      "select a from t returning a;"
    rejects(mysql, "UPDATE t SET a = 1 RETURNING a")
    rejects(mysql, "DELETE FROM t RETURNING a")
  test "upserts":
    check $parseSql("INSERT INTO t (a) VALUES (1) ON CONFLICT (a) DO NOTHING",
        sqlDriver = pgsql) ==
      "insert into t (a ) values (1 ) on conflict (a ) do nothing;"
    rejects(mysql,
      "INSERT INTO t (a) VALUES (1) ON CONFLICT (a) DO NOTHING")
    check $parseSql(
      "INSERT INTO t (a) VALUES (1) ON DUPLICATE KEY UPDATE a = 2",
      sqlDriver = mysql) ==
      "insert into t (a ) values (1 ) on duplicate key update a  = 2;"
    rejects(pgsql,
      "INSERT INTO t (a) VALUES (1) ON DUPLICATE KEY UPDATE a = 2")
  test "replace mysql/sqlite only":
    check $parseSql("REPLACE INTO t (a) VALUES (1)", sqlDriver = mysql) ==
      "replace into t (a ) values (1 );"
    rejects(pgsql, "REPLACE INTO t (a) VALUES (1)")
  test "insert select + delete using":
    check $parseSql("INSERT INTO t (a) SELECT a FROM u", sqlDriver = generic) ==
      "insert into t (a ) select a from u;"
    check $parseSql("DELETE FROM t USING u WHERE t.a = u.a",
        sqlDriver = pgsql) ==
      "delete from t using u where t.a = u.a;"

suite "ddl and utility":
  test "create view / schema":
    check $parseSql("CREATE VIEW v AS SELECT a FROM t", sqlDriver = generic) ==
      "create view v as select a from t;"
    check $parseSql("CREATE SCHEMA IF NOT EXISTS s", sqlDriver = generic) ==
      "create schema if not exists s;"
  test "sqlite pragma/vacuum":
    check $parseSql("PRAGMA journal_mode = WAL", sqlDriver = sqlite) ==
      "pragma journal_mode  = WAL;"
    check $parseSql("VACUUM", sqlDriver = sqlite) == "vacuum;"
    rejects(pgsql, "PRAGMA journal_mode = WAL")
    rejects(mysql, "VACUUM")
  test "alter table":
    check $parseSql("ALTER TABLE t ADD COLUMN a VARCHAR(10)",
        sqlDriver = generic, considerTypeParams = true) ==
      "alter table t add a  VARCHAR(10) ;"
    check $parseSql("DROP TABLE IF EXISTS t", sqlDriver = generic) ==
      "drop table if exists t;"
