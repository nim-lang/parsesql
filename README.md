# parsesql
The `parsesql` module implements a high performance SQL file parser. It handles PostgreSQL, MySQL, and SQLite syntax plus the SQL ANSI standard, with strict per-dialect validation.

Unstable API. `lexbase`/`streams` based; `parseSql(Stream|string)` is backward compatible.

## Dialects
Select via `parseSql(..., sqlDriver)` (default: `generic`, accepts all syntax):
- `pgsql`: `$1` placeholders, `::` casts, `ILIKE`, `DISTINCT ON`, `FETCH FIRST`,
  `RETURNING`, `ON CONFLICT`, dollar-quoted strings, `OVER` windows.
- `mysql`: `?` placeholders, backtick idents, `#` comments, `ON DUPLICATE KEY UPDATE`,
  `REPLACE INTO`, `LIMIT a,b`, `ENGINE=`, `MODIFY/CHANGE COLUMN`, backslash escapes.
- `sqlite`: `?`/`?NN`/`:name`/`@name`/`$name` placeholders, `[ident]` quoting,
  `INSERT OR ...`, `ON CONFLICT`, `RETURNING`, `REPLACE INTO`, `LIMIT a,b`,
  `WITHOUT ROWID`/`STRICT`, `PRAGMA`/`VACUUM`/`ATTACH`.
- `generic`: union of all features, no strict validation.

Example:
```nim
parseSql("SELECT a FROM t WHERE b = $1", sqlDriver = pgsql)
parseSql("SELECT * FROM t WHERE x = ?", sqlDriver = mysql)
parseSql("SELECT * FROM t WHERE x = :n", sqlDriver = sqlite)
```

## Features (parity with `openparser/sql`)
- Strict per-driver validation: placeholders (`$1`, `?`, `:name`, `@name`, `$name`),
  quotes (backtick, `[]`, `""`), `#` comments, `::`, `ILIKE`, `DISTINCT ON`,
  `FETCH FIRST`, `RETURNING`, `ON CONFLICT` / `ON DUPLICATE KEY`, `REPLACE INTO`,
  `LIMIT a,b`, window `OVER`, dollar-quote, `PRAGMA`/`VACUUM`/`ATTACH`.
- Expressions: `CASE`, `CAST(x AS type)`, `EXISTS (SELECT...)`, `::type`,
  `IS [NOT]`, `NOT LIKE/ILIKE/IN/BETWEEN`, prefix `NOT/+/-/~`, dotted `a.b.c`, `a.*`,
  function calls with `DISTINCT`/`ALL`/`*`, JSON ops `->`, `->>`, `#>`, `#>>`.
- `SELECT`: `WITH [RECURSIVE]`, implicit aliases, `DISTINCT ON`, `FROM` with
  joins (`INNER/LEFT/RIGHT/FULL/CROSS/NATURAL/OUTER`), `ON`/`USING`,
  parenthesized join/subquery sources, `WHERE/GROUP BY/HAVING/ORDER BY`,
  `LIMIT/OFFSET/FETCH/RETURNING`, `UNION/INTERSECT/EXCEPT [ALL|DISTINCT]` chaining.
- DML: multi-row `VALUES`, `INSERT ... SELECT`, `INSERT OR ...`, upserts,
  `REPLACE INTO`, `DELETE ... USING/ORDER BY/LIMIT`, `UPDATE ... FROM/ORDER BY/LIMIT`,
  `RETURNING`.
- DDL: `CREATE TABLE/TYPE/INDEX/VIEW/SCHEMA`, `IF NOT EXISTS`, named constraints,
  `ON DELETE/UPDATE`, `DEFERRABLE`, `GENERATED ... AS IDENTITY`, `WITHOUT ROWID`,
  `STRICT`, `ENGINE=`, `UNIQUE ... WHERE`, `ALTER TABLE ... ADD/DROP/ALTER/RENAME`,
  MySQL `MODIFY/CHANGE COLUMN`, `DROP ... IF EXISTS ... [CASCADE|RESTRICT]`,
  `PRAGMA`, `VACUUM`, `ATTACH`.
- Lexer: `--`/`#`/`/* */` comments, `'...'`, `E'...'`, `B'...'`, `X'...'`,
  `$tag$...$tag$`, numeric/scientific literals, `?`/`:name`/`@name`/`$1` placeholders.
- Errors include `filename(line, col)` plus source-line snippet with caret.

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
- [ ] `renderSql` `dialect` parameter for API parity with the reference module
- [ ] `considerTypeParams = false` default drops `(n)` widths (legacy); decide whether to always preserve
- [ ] Legacy renderer spacing quirks (`a  = 1`, `(id )`) vs reference style; pick one and repin tests
- [ ] Export granular parse procs (`parseExpression`, `parseCreate`, `parseDrop`, ...) like the reference
- [ ] `SqlParseError` inherits `ValueError`; reference uses `CatchableError` (compat decision)

Out of scope by design:
- [ ] `fromSqlFile` / memfiles input (the `lexbase`/`streams` API is kept)

## Usage
```nim
import parsesql
let ast = parseSql("SELECT a FROM t WHERE b = $1", sqlDriver = pgsql)
echo ast  # renderSql
echo treeRepr(ast)
```

