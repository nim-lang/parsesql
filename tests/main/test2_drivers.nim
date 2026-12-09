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

suite "placeholders":
  test "pgsql $n ok, others rejected":
    check $parseSql("SELECT a FROM t WHERE b = $1", sqlDriver = pgsql) ==
      "select a from t where b = $1;"
    rejects(pgsql, "SELECT a FROM t WHERE b = ?")
    rejects(pgsql, "SELECT a FROM t WHERE b = :name")
    rejects(pgsql, "SELECT a FROM t WHERE b = @name")
  test "mysql ? ok":
    check $parseSql("SELECT a FROM t WHERE b = ?", sqlDriver = mysql) ==
      "select a from t where b = ?;"
    rejects(mysql, "SELECT a FROM t WHERE b = $1")
    rejects(mysql, "SELECT a FROM t WHERE b = :name")
  test "sqlite named + qmark ok":
    check $parseSql("SELECT a FROM t WHERE b = ?1", sqlDriver = sqlite) ==
      "select a from t where b = ?1;"
    check $parseSql("SELECT a FROM t WHERE b = :n", sqlDriver = sqlite) ==
      "select a from t where b = :n;"
    check $parseSql("SELECT a FROM t WHERE b = @n", sqlDriver = sqlite) ==
      "select a from t where b = @n;"
    check $parseSql("SELECT a FROM t WHERE b = $n", sqlDriver = sqlite) ==
      "select a from t where b = $n;"
    rejects(sqlite, "SELECT a FROM t WHERE b = $1")
  test "generic accepts everything":
    check $parseSql("SELECT $1", sqlDriver = generic) == "select $1;"
    check $parseSql("SELECT ?", sqlDriver = generic) == "select ?;"
    check $parseSql("SELECT :n", sqlDriver = generic) == "select :n;"

suite "quotes and comments":
  test "pgsql rejects backticks, accepts dollar-quote":
    rejects(pgsql, "SELECT `a` FROM t")
    check $parseSql("SELECT $$hello$$", sqlDriver = pgsql) == "select 'hello';"
    check $parseSql("SELECT $tag$x$tag$", sqlDriver = pgsql) == "select 'x';"
  test "mysql hash comment + backticks":
    check $parseSql("SELECT a # hello\nFROM t", sqlDriver = mysql) ==
      "select a from t;"
  test "pgsql rejects hash comments":
    rejects(pgsql, "SELECT a # hello\nFROM t")
    rejects(sqlite, "SELECT a # hello\nFROM t")
  test "sqlite bracket quoting":
    check $parseSql("SELECT [a] FROM t", sqlDriver = sqlite) ==
      "select \"a\" from t;"
  test "cast operator strict":
    check $parseSql("SELECT a::int FROM t", sqlDriver = pgsql) ==
      "select a :: int from t;"
    rejects(mysql, "SELECT a::int FROM t")
    rejects(sqlite, "SELECT a::int FROM t")
  test "bit/hex literals":
    check $parseSql("SELECT B'01', X'1F' FROM t", sqlDriver = generic) ==
      "select B'01', X'1F' from t;"
