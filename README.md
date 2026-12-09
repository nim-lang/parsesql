# parsesql

`parsesql` parses SQL in Nim into a tree you can inspect, transform, or print back out. It understands PostgreSQL, MySQL, and SQLite, plus standard SQL.

```nim
import parsesql

let ast = parseSql("SELECT a FROM t WHERE b = $1", sqlDriver = pgsql)
echo ast          # print it back out
echo treeRepr(ast) # look at the tree
```

The API is marked unstable, and parsing is built on `lexbase`/`streams`, so both strings and streams work.

## Databases

Pick a driver with `parseSql(..., sqlDriver)`. The default is `generic`, which accepts everything. Choose a real driver and syntax from other databases is rejected instead of silently accepted.

- PostgreSQL (`pgsql`): `$1` placeholders, `::` casts, `ILIKE`, `DISTINCT ON`, `FETCH FIRST n ROWS ONLY`, `RETURNING`, `ON CONFLICT`, dollar-quoted strings, window functions.
- MySQL (`mysql`): `?` placeholders, backtick identifiers, `#` comments, `ON DUPLICATE KEY UPDATE`, `REPLACE INTO`, `LIMIT offset, count`, `ENGINE=`, `MODIFY/CHANGE COLUMN`, backslash escapes.
- SQLite (`sqlite`): `?`, `?NN`, `:name`, `@name` and `$name` placeholders, `[bracket]` identifiers, `INSERT OR ...`, `ON CONFLICT`, `RETURNING`, `WITHOUT ROWID`, `STRICT`, `PRAGMA`, `VACUUM`, `ATTACH`.
- Generic (`generic`, the default): accepts all of the above. Handy when you work with several databases at once.

```nim
parseSql("SELECT a FROM t WHERE b = $1", sqlDriver = pgsql)
parseSql("SELECT a FROM t WHERE b = ?", sqlDriver = mysql)
parseSql("SELECT a FROM t WHERE x = :name", sqlDriver = sqlite)
```

Using the wrong syntax for the chosen database raises `SqlParseError`:

```nim
try:
  discard parseSql("SELECT `a` FROM t", sqlDriver = pgsql)
except SqlParseError as e:
  echo e.msg
```

## What it can parse

Reading data: `SELECT` with joins (`INNER`, `LEFT`, `RIGHT`, `FULL`, `CROSS`, `NATURAL`), subqueries, `WHERE`, `GROUP BY`, `HAVING`, `ORDER BY`, `LIMIT`/`OFFSET`, set operations (`UNION`, `INTERSECT`, `EXCEPT`), common table expressions (`WITH ...`), window functions (`OVER`), `CASE`, `CAST`, and `EXISTS`.

Writing data: `INSERT` (multi-row `VALUES`, `INSERT ... SELECT`, `INSERT OR ...`), upserts (`ON CONFLICT`, `ON DUPLICATE KEY UPDATE`), `REPLACE INTO`, `UPDATE ... FROM`, `DELETE ... USING`, and `RETURNING` where the database supports it.

Schemas: `CREATE TABLE` (column types, defaults, `NOT NULL`, `UNIQUE`, `PRIMARY KEY`, `FOREIGN KEY`, `CHECK`), `CREATE VIEW`, `CREATE INDEX`, `CREATE SCHEMA`, `ALTER TABLE ... ADD/DROP/ALTER/RENAME`, `DROP ... IF EXISTS`, and the SQLite helpers (`PRAGMA`, `VACUUM`, `ATTACH`).

Text handling: strings (`'...'`, `E'...'`, dollar-quoted), bit and hex literals, numbers including scientific notation, `--` and `/* */` comments, and placeholders for prepared statements.

## More examples

Join with a filter:

```nim
let ast = parseSql("""
  SELECT id FROM a
  JOIN b ON a.id = b.id
  WHERE a.id IS NOT NULL
""")
echo ast
```

Insert and get the row back (PostgreSQL, SQLite):

```nim
let ast = parseSql(
  "INSERT INTO t (a) VALUES (1) ON CONFLICT (a) DO NOTHING RETURNING a",
  sqlDriver = pgsql)
echo ast
```

A common table expression:

```nim
let ast = parseSql("WITH c AS (SELECT 1) SELECT * FROM c")
echo ast
```

Create a table:

```nim
let ast = parseSql("""
  CREATE TABLE IF NOT EXISTS holidays (
    num_weeks int,
    happiness text NOT NULL DEFAULT 'happy'
  )
""")
echo ast
```

Read from a file with a stream:

```nim
import std/streams
let s = newFileStream("schema.sql", fmRead)
defer: s.close()
let ast = parseSql(s, "schema.sql", sqlDriver = sqlite)
```

When something fails to parse, the message shows the file, line, column, the offending line, and a caret under the exact token:

```nim
try:
  discard parseSql("SELECT a # hello", sqlDriver = pgsql)
except SqlParseError as e:
  echo e.msg
```

## API notes

- `parseSql(input: string, filename = "", considerTypeParams = false, sqlDriver = generic)` parses a string.
- `parseSql(input: Stream, filename: string, ...)` parses a stream, so large files never have to live in one string.
- `considerTypeParams = true` keeps column widths such as `VARCHAR(10)` in the tree. By default they are dropped, matching the historical behavior.
- `renderSql(node, upperCase = false)` (also called via `$node`) prints the tree back to SQL.
- `treeRepr(node)` prints the tree shape, which is great for debugging.

## Roadmap

Done:
- [x] Dialects `generic`/`pgsql`/`mysql`/`sqlite` with strict per-driver validation
- [x] Placeholders (`$1`, `?`, `:name`, `@name`, `$name`), quotes, `#` comments, `::` cast
- [x] `CASE`, `CAST(x AS type)`, `EXISTS (SELECT...)`, `IS [NOT]`, `NOT LIKE/IN/BETWEEN`
- [x] `WITH [RECURSIVE]`, `UNION`/`INTERSECT`/`EXCEPT` chaining, `DISTINCT ON`, `FETCH FIRST`
- [x] Window `OVER`, `RETURNING`, `ON CONFLICT` / `ON DUPLICATE KEY`, `REPLACE INTO`, `INSERT OR ...`
- [x] DDL: views/schemas, `ALTER TABLE`, `DROP ... IF EXISTS ... [CASCADE|RESTRICT]`, `PRAGMA`/`VACUUM`/`ATTACH`
- [x] Lexer fixes: `B''`/`X''` literals, `#` comment vs `#>` operator disambiguation
- [x] Errors carry `filename(line, col)` plus source-line snippet with caret
- [x] `testament all` and `nimble test` green

Still open:
- [ ] `PRAGMA name(args)` call form (only `PRAGMA name = value` is parsed)
- [ ] Optional dialect parameter on `renderSql`
- [ ] `considerTypeParams = false` default drops `(n)` widths (legacy); decide whether to always preserve
- [ ] Legacy renderer spacing quirks (`a  = 1`, `(id )`); pick one style and repin tests
- [ ] Export smaller building-block procedures (expressions, `CREATE`/`DROP` helpers)
- [ ] Decide whether `SqlParseError` should inherit `CatchableError` instead of `ValueError`

Out of scope by design:
- [ ] File-backed parsing without streams (the `lexbase`/`streams` API is kept)
