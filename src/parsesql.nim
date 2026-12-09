#
#
#            Nim's Runtime Library
#        (c) Copyright 2009 Andreas Rumpf
#
#    See the file "copying.txt", included in this
#    distribution, for details about the copyright.
#

## The `parsesql` module implements a high performance SQL file
## parser. It parses PostgreSQL syntax and the SQL ANSI standard.
##
## Unstable API.

import std/[strutils, lexbase]
import std/private/decode_helpers

when defined(nimPreviewSlimSystem):
  import std/assertions

# ------------------- scanner -------------------------------------------------

type
  SqlDriver* = enum ## SQL dialect for strict per-driver validation.
    generic,  ## accept all syntax (default, preserves legacy behaviour)
    pgsql,    ## PostgreSQL
    mysql,    ## MySQL
    sqlite    ## SQLite

  SqlFeature* = enum
    featHashComment,
    featBacktickIdent,
    featBracketIdent,
    featDoubleQuoteIdent,
    featDoubleQuoteString,
    featBackslashEscape,
    featPlaceholderPg,
    featPlaceholderQmark,
    featPlaceholderNamed,
    featCastOperator,
    featLimitComma,
    featFetchFirst,
    featReturning,
    featOnConflict,
    featOnDuplicateKey,
    featReplaceInto,
    featDistinctOn,
    featWindow,
    featDollarQuote,
    featIlike,
    featPragma

  TokKind = enum            ## enumeration of all SQL tokens
    tkInvalid,              ## invalid token
    tkEof,                  ## end of file reached
    tkIdentifier,           ## abc
    tkQuotedIdentifier,     ## "abc"
    tkStringConstant,       ## 'abc'
    tkEscapeConstant,       ## e'abc'
    tkDollarQuotedConstant, ## $tag$abc$tag$
    tkBitStringConstant,    ## B'00011'
    tkHexStringConstant,    ## x'00011'
    tkInteger,
    tkNumeric,
    tkOperator,             ## + - * / < > = ~ ! @ # % ^ & | ` ?
    tkSemicolon,            ## ';'
    tkColon,                ## ':'
    tkComma,                ## ','
    tkParLe,                ## '('
    tkParRi,                ## ')'
    tkBracketLe,            ## '['
    tkBracketRi,            ## ']'
    tkDot,                  ## '.'
    tkPlaceholder           ## $1, ?, :name, @name

  Token = object    # a token
    kind: TokKind   # the type of the token
    literal: string # the parsed (string) literal

  SqlLexer* = object of BaseLexer ## the parser object.
    filename: string
    dialect*: SqlDriver

const
  tokKindToStr: array[TokKind, string] = [
    "invalid", "[EOF]", "identifier", "quoted identifier", "string constant",
    "escape string constant", "dollar quoted constant", "bit string constant",
    "hex string constant", "integer constant", "numeric constant", "operator",
    ";", ":", ",", "(", ")", "[", "]", ".", "placeholder"
  ]

  reservedKeywords = @[
    "not", "null", "primary", "key", "unique", "default",
    "references", "check", "generated", "constraint", "collate",
    "foreign",
    "select", "from", "where", "group", "having", "order", "limit", "offset",
    "insert", "update", "delete", "create", "drop", "alter", "truncate",
    "replace",
    "table", "type", "enum", "view", "index", "into", "values", "set",
    "as", "and", "or", "in", "is", "like", "ilike", "between", "distinct",
    "join", "inner", "left", "right", "full", "cross", "natural", "outer",
    "using", "on",
    "returning", "if", "exists", "all", "case", "when", "then", "else", "end",
    "union", "intersect", "except", "with", "recursive", "lateral", "for",
    "each", "row", "grant", "revoke", "comment", "analyze", "explain",
    "cascade",
    "restrict", "by",
    "pragma", "vacuum", "attach", "detach", "conflict", "duplicate",
    "fetch", "first", "rows", "only", "over", "partition", "range",
    "engine", "auto_increment",
    "count",
  ]

proc dialectAllows*(d: SqlDriver, f: SqlFeature): bool =
  ## Strict capability matrix. `generic` allows everything.
  if d == generic: return true
  case f
  of featHashComment: d == mysql
  of featBacktickIdent: d in {mysql, sqlite}
  of featBracketIdent: d == sqlite
  of featDoubleQuoteIdent: d in {pgsql, sqlite}
  of featDoubleQuoteString: d == mysql
  of featBackslashEscape: d == mysql
  of featPlaceholderPg: d == pgsql
  of featPlaceholderQmark: d in {mysql, sqlite}
  of featPlaceholderNamed: d == sqlite
  of featCastOperator: d == pgsql
  of featLimitComma: d in {mysql, sqlite}
  of featFetchFirst: d == pgsql
  of featReturning: d in {pgsql, sqlite}
  of featOnConflict: d in {pgsql, sqlite}
  of featOnDuplicateKey: d == mysql
  of featReplaceInto: d in {mysql, sqlite}
  of featDistinctOn: d == pgsql
  of featWindow: d in {pgsql, sqlite}
  of featDollarQuote: d == pgsql
  of featIlike: d == pgsql
  of featPragma: d == sqlite

proc dialectName*(d: SqlDriver): string =
  case d
  of generic: "generic"
  of pgsql: "pgsql"
  of mysql: "mysql"
  of sqlite: "sqlite"

proc isReserved*(s: string): bool =
  ## Case-insensitive reserved keyword check (generic dialect).
  let low = s.toLowerAscii
  for kw in reservedKeywords:
    if low == kw: return true
  return false

proc isReserved*(s: string, d: SqlDriver): bool =
  if isReserved(s): return true
  # generic list already covers pgsql/mysql/sqlite extras for now
  return false

proc close(L: var SqlLexer) =
  lexbase.close(L)

proc getColumn(L: SqlLexer): int =
  ## get the current column the parser has arrived at.
  result = getColNumber(L, L.bufpos)

proc getLine(L: SqlLexer): int =
  result = L.lineNumber

proc handleOctChar(c: var SqlLexer, xi: var int) =
  if c.buf[c.bufpos] in {'0'..'7'}:
    xi = (xi shl 3) or (ord(c.buf[c.bufpos]) - ord('0'))
    inc(c.bufpos)

proc getEscapedChar(c: var SqlLexer, tok: var Token) =
  inc(c.bufpos)
  case c.buf[c.bufpos]
  of 'n', 'N':
    add(tok.literal, '\L')
    inc(c.bufpos)
  of 'r', 'R', 'c', 'C':
    add(tok.literal, '\c')
    inc(c.bufpos)
  of 'l', 'L':
    add(tok.literal, '\L')
    inc(c.bufpos)
  of 'f', 'F':
    add(tok.literal, '\f')
    inc(c.bufpos)
  of 'e', 'E':
    add(tok.literal, '\e')
    inc(c.bufpos)
  of 'a', 'A':
    add(tok.literal, '\a')
    inc(c.bufpos)
  of 'b', 'B':
    add(tok.literal, '\b')
    inc(c.bufpos)
  of 'v', 'V':
    add(tok.literal, '\v')
    inc(c.bufpos)
  of 't', 'T':
    add(tok.literal, '\t')
    inc(c.bufpos)
  of '\'', '\"':
    add(tok.literal, c.buf[c.bufpos])
    inc(c.bufpos)
  of '\\':
    add(tok.literal, '\\')
    inc(c.bufpos)
  of 'x', 'X':
    inc(c.bufpos)
    var xi = 0
    if handleHexChar(c.buf[c.bufpos], xi):
      inc(c.bufpos)
      if handleHexChar(c.buf[c.bufpos], xi):
        inc(c.bufpos)
    add(tok.literal, chr(xi))
  of '0'..'7':
    var xi = 0
    handleOctChar(c, xi)
    handleOctChar(c, xi)
    handleOctChar(c, xi)
    if (xi <= 255): add(tok.literal, chr(xi))
    else: tok.kind = tkInvalid
  else: tok.kind = tkInvalid

proc handleCRLF(c: var SqlLexer, pos: int): int =
  case c.buf[pos]
  of '\c': result = lexbase.handleCR(c, pos)
  of '\L': result = lexbase.handleLF(c, pos)
  else: result = pos

proc skip(c: var SqlLexer) =
  var pos = c.bufpos
  var nested = 0
  while true:
    case c.buf[pos]
    of ' ', '\t':
      inc(pos)
    of '-':
      if c.buf[pos+1] == '-':
        while not (c.buf[pos] in {'\c', '\L', lexbase.EndOfFile}): inc(pos)
      else:
        break
    of '#':
      if not dialectAllows(c.dialect, featHashComment):
        break
      # '#>' / '#>>' are JSON operators, not comments (for generic/pgsql)
      if c.buf[pos+1] in {'>'}:
        break
      while not (c.buf[pos] in {'\c', '\L', lexbase.EndOfFile}): inc(pos)
    of '/':
      if c.buf[pos+1] == '*':
        inc(pos, 2)
        while true:
          case c.buf[pos]
          of '\0': break
          of '\c', '\L':
            pos = handleCRLF(c, pos)
          of '*':
            if c.buf[pos+1] == '/':
              inc(pos, 2)
              if nested <= 0: break
              dec(nested)
            else:
              inc(pos)
          of '/':
            if c.buf[pos+1] == '*':
              inc(pos, 2)
              inc(nested)
            else:
              inc(pos)
          else: inc(pos)
      else: break
    of '\c', '\L':
      pos = handleCRLF(c, pos)
    else:
      break # EndOfFile also leaves the loop
  c.bufpos = pos

proc getString(c: var SqlLexer, tok: var Token, kind: TokKind) =
  var pos = c.bufpos + 1
  tok.kind = kind
  block parseLoop:
    while true:
      while true:
        var ch = c.buf[pos]
        if ch == '\'':
          if c.buf[pos+1] == '\'':
            inc(pos, 2)
            add(tok.literal, '\'')
          else:
            inc(pos)
            break
        elif ch in {'\c', '\L', lexbase.EndOfFile}:
          tok.kind = tkInvalid
          break parseLoop
        elif (ch == '\\') and kind == tkEscapeConstant:
          c.bufpos = pos
          getEscapedChar(c, tok)
          pos = c.bufpos
        else:
          add(tok.literal, ch)
          inc(pos)
      c.bufpos = pos
      var line = c.lineNumber
      skip(c)
      if c.lineNumber > line:
        # a new line whitespace has been parsed, so we check if the string
        # continues after the whitespace:
        pos = c.bufpos
        if c.buf[pos] == '\'': inc(pos)
        else: break parseLoop
      else: break parseLoop
  c.bufpos = pos

proc getDollarString(c: var SqlLexer, tok: var Token) =
  var pos = c.bufpos + 1
  tok.kind = tkDollarQuotedConstant
  var tag = "$"
  while c.buf[pos] in IdentChars:
    add(tag, c.buf[pos])
    inc(pos)
  if c.buf[pos] == '$': inc(pos)
  else:
    tok.kind = tkInvalid
    return
  while true:
    case c.buf[pos]
    of '\c', '\L':
      pos = handleCRLF(c, pos)
      add(tok.literal, "\L")
    of '\0':
      tok.kind = tkInvalid
      break
    of '$':
      inc(pos)
      var tag2 = "$"
      while c.buf[pos] in IdentChars:
        add(tag2, c.buf[pos])
        inc(pos)
      if c.buf[pos] == '$': inc(pos)
      if tag2 == tag: break
      add(tok.literal, tag2)
      add(tok.literal, '$')
    else:
      add(tok.literal, c.buf[pos])
      inc(pos)
  c.bufpos = pos

proc getSymbol(c: var SqlLexer, tok: var Token) =
  var pos = c.bufpos
  while true:
    add(tok.literal, c.buf[pos])
    inc(pos)
    if c.buf[pos] notin {'a'..'z', 'A'..'Z', '0'..'9', '_', '$',
        '\128'..'\255'}:
      break
  c.bufpos = pos
  tok.kind = tkIdentifier

proc getQuotedIdentifier(c: var SqlLexer, tok: var Token, quote = '\"') =
  var pos = c.bufpos + 1
  tok.kind = tkQuotedIdentifier
  while true:
    var ch = c.buf[pos]
    if ch == quote:
      if c.buf[pos+1] == quote:
        inc(pos, 2)
        add(tok.literal, quote)
      else:
        inc(pos)
        break
    elif ch in {'\c', '\L', lexbase.EndOfFile}:
      tok.kind = tkInvalid
      break
    else:
      add(tok.literal, ch)
      inc(pos)
  c.bufpos = pos

proc getBitHexString(c: var SqlLexer, tok: var Token, validChars: set[char]) =
  var pos = c.bufpos + 1
  block parseLoop:
    while true:
      while true:
        var ch = c.buf[pos]
        if ch in validChars:
          add(tok.literal, ch)
          inc(pos)
        elif ch == '\'':
          inc(pos)
          break
        else:
          tok.kind = tkInvalid
          break parseLoop
      c.bufpos = pos
      var line = c.lineNumber
      skip(c)
      if c.lineNumber > line:
        # a new line whitespace has been parsed, so we check if the string
        # continues after the whitespace:
        pos = c.bufpos
        if c.buf[pos] == '\'': inc(pos)
        else: break parseLoop
      else: break parseLoop
  c.bufpos = pos

proc getNumeric(c: var SqlLexer, tok: var Token) =
  tok.kind = tkInteger
  var pos = c.bufpos
  while c.buf[pos] in Digits:
    add(tok.literal, c.buf[pos])
    inc(pos)
  if c.buf[pos] == '.':
    tok.kind = tkNumeric
    add(tok.literal, c.buf[pos])
    inc(pos)
    while c.buf[pos] in Digits:
      add(tok.literal, c.buf[pos])
      inc(pos)
  if c.buf[pos] in {'E', 'e'}:
    tok.kind = tkNumeric
    add(tok.literal, c.buf[pos])
    inc(pos)
    if c.buf[pos] == '+':
      inc(pos)
    elif c.buf[pos] == '-':
      add(tok.literal, c.buf[pos])
      inc(pos)
    if c.buf[pos] in Digits:
      while c.buf[pos] in Digits:
        add(tok.literal, c.buf[pos])
        inc(pos)
    else:
      tok.kind = tkInvalid
  c.bufpos = pos

proc getOperator(c: var SqlLexer, tok: var Token) =
  const operators = {'+', '-', '*', '/', '<', '>', '=', '~', '!', '@', '#', '%',
                     '^', '&', '|', '`', '?'}
  tok.kind = tkOperator
  var pos = c.bufpos
  var trailingPlusMinus = false
  while true:
    case c.buf[pos]
    of '-':
      if c.buf[pos] == '-': break
      if not trailingPlusMinus and c.buf[pos+1] notin operators and
           tok.literal.len > 0: break
    of '/':
      if c.buf[pos] == '*': break
    of '~', '!', '@', '#', '%', '^', '&', '|', '`', '?':
      trailingPlusMinus = true
    of '+':
      if not trailingPlusMinus and c.buf[pos+1] notin operators and
           tok.literal.len > 0: break
    of '*', '<', '>', '=': discard
    else: break
    add(tok.literal, c.buf[pos])
    inc(pos)
  c.bufpos = pos

proc getTok(c: var SqlLexer, tok: var Token) =
  tok.kind = tkInvalid
  setLen(tok.literal, 0)
  skip(c)
  case c.buf[c.bufpos]
  of ';':
    tok.kind = tkSemicolon
    inc(c.bufpos)
    add(tok.literal, ';')
  of ',':
    tok.kind = tkComma
    inc(c.bufpos)
    add(tok.literal, ',')
  of ':':
    if c.buf[c.bufpos + 1] == ':':
      tok.kind = tkOperator
      add(tok.literal, "::")
      inc(c.bufpos, 2)
    elif c.buf[c.bufpos + 1] in {'a'..'z', 'A'..'Z', '_'}:
      tok.kind = tkPlaceholder
      add(tok.literal, ':')
      inc(c.bufpos)
      while c.buf[c.bufpos] in {'a'..'z', 'A'..'Z', '0'..'9', '_'}:
        add(tok.literal, c.buf[c.bufpos])
        inc(c.bufpos)
    else:
      tok.kind = tkColon
      inc(c.bufpos)
      add(tok.literal, ':')
  of '?':
    tok.kind = tkPlaceholder
    add(tok.literal, '?')
    inc(c.bufpos)
    while c.buf[c.bufpos] in {'0'..'9'}:
      add(tok.literal, c.buf[c.bufpos])
      inc(c.bufpos)
  of '@':
    if c.buf[c.bufpos + 1] in {'a'..'z', 'A'..'Z', '_'}:
      tok.kind = tkPlaceholder
      add(tok.literal, '@')
      inc(c.bufpos)
      while c.buf[c.bufpos] in {'a'..'z', 'A'..'Z', '0'..'9', '_'}:
        add(tok.literal, c.buf[c.bufpos])
        inc(c.bufpos)
    else:
      add(tok.literal, c.buf[c.bufpos])
      inc(c.bufpos)
  of 'e', 'E':
    if c.buf[c.bufpos + 1] == '\'':
      inc(c.bufpos)
      getString(c, tok, tkEscapeConstant)
    else:
      getSymbol(c, tok)
  of 'b', 'B':
    if c.buf[c.bufpos + 1] == '\'':
      tok.kind = tkBitStringConstant
      inc(c.bufpos)
      getBitHexString(c, tok, {'0'..'1'})
    else:
      getSymbol(c, tok)
  of 'x', 'X':
    if c.buf[c.bufpos + 1] == '\'':
      tok.kind = tkHexStringConstant
      inc(c.bufpos)
      getBitHexString(c, tok, {'a'..'f', 'A'..'F', '0'..'9'})
    else:
      getSymbol(c, tok)
  of '$':
    # Try $tag$...$tag$ dollar-quote first; else $1 / $name placeholders.
    var j = c.bufpos + 1
    while c.buf[j] in IdentChars:
      inc(j)
    if c.buf[j] == '$':
      getDollarString(c, tok)
    elif c.buf[c.bufpos + 1] in {'0'..'9'}:
      tok.kind = tkPlaceholder
      add(tok.literal, '$')
      inc(c.bufpos)
      while c.buf[c.bufpos] in {'0'..'9'}:
        add(tok.literal, c.buf[c.bufpos])
        inc(c.bufpos)
    elif c.buf[c.bufpos + 1] in {'a'..'z', 'A'..'Z', '_'}:
      tok.kind = tkPlaceholder
      add(tok.literal, '$')
      inc(c.bufpos)
      while c.buf[c.bufpos] in {'a'..'z', 'A'..'Z', '0'..'9', '_'}:
        add(tok.literal, c.buf[c.bufpos])
        inc(c.bufpos)
    else:
      getDollarString(c, tok)
  of '[':
    # SQLite [ident] quoting when allowed and well-formed; else array brackets.
    if dialectAllows(c.dialect, featBracketIdent):
      var k = c.bufpos + 1
      var inner = ""
      var ok = false
      while true:
        let ch = c.buf[k]
        if ch == ']':
          ok = true
          break
        elif ch in {'\c', '\L', '\0'}:
          break
        else:
          add(inner, ch)
          inc(k)
      if ok and inner.len > 0:
        tok.kind = tkQuotedIdentifier
        tok.literal = inner
        c.bufpos = k + 1
      else:
        tok.kind = tkBracketLe
        inc(c.bufpos)
        add(tok.literal, '[')
    else:
      tok.kind = tkBracketLe
      inc(c.bufpos)
      add(tok.literal, '[')
  of ']':
    tok.kind = tkBracketRi
    inc(c.bufpos)
    add(tok.literal, ']')
  of '(':
    tok.kind = tkParLe
    inc(c.bufpos)
    add(tok.literal, '(')
  of ')':
    tok.kind = tkParRi
    inc(c.bufpos)
    add(tok.literal, ')')
  of '.':
    if c.buf[c.bufpos + 1] in Digits:
      getNumeric(c, tok)
    else:
      tok.kind = tkDot
      inc(c.bufpos)
    add(tok.literal, '.')
  of '0'..'9': getNumeric(c, tok)
  of '\'': getString(c, tok, tkStringConstant)
  of '"': getQuotedIdentifier(c, tok, '"')
  of '`':
    if not dialectAllows(c.dialect, featBacktickIdent):
      tok.kind = tkInvalid
      add(tok.literal, '`')
      inc(c.bufpos)
    else:
      getQuotedIdentifier(c, tok, '`')
  of lexbase.EndOfFile:
    tok.kind = tkEof
    tok.literal = "[EOF]"
  of '#':
    # '#' line comments only mysql; JSON ops #>, #>> allowed for all.
    if not dialectAllows(c.dialect, featHashComment):
      if c.buf[c.bufpos+1] in {'>'}:
        getOperator(c, tok)
      else:
        tok.kind = tkInvalid
        add(tok.literal, '#')
        inc(c.bufpos)
    else:
      getOperator(c, tok)
  of 'a', 'c', 'd', 'f'..'w', 'y', 'z', 'A', 'C', 'D', 'F'..'W', 'Y', 'Z', '_',
     '\128'..'\255':
    getSymbol(c, tok)
  of '+', '-', '*', '/', '<', '>', '=', '~', '!', '%',
     '^', '&', '|':
    getOperator(c, tok)
  else:
    add(tok.literal, c.buf[c.bufpos])
    inc(c.bufpos)

proc getContext(L: SqlLexer): string =
  # Show the current line and place caret at token position.
  let rawPos = L.bufpos
  let total = len(L.buf)
  let atPos = max(0, min(rawPos, total))
  var lineStart = atPos
  while lineStart > 0 and L.buf[lineStart - 1] != '\n':
    dec lineStart
  var lineEnd = atPos
  while lineEnd < total and L.buf[lineEnd] notin {'\n', '\r', '\0'}:
    inc lineEnd
  var snippet = newStringOfCap(max(0, lineEnd - lineStart))
  for i in lineStart ..< lineEnd:
    snippet.add(L.buf[i])
  let markerPos = max(0, min(snippet.len, atPos - lineStart))
  result = snippet & "\n" & repeat(' ', markerPos) & "^"

proc errorStr(L: SqlLexer, msg: string): string =
  result = "$1($2, $3) Error: $4\n$5" % [L.filename, $getLine(L),
    $getColumn(L), msg, getContext(L)]


# ----------------------------- parser ----------------------------------------

# Operator/Element   Associativity  Description
# .                  left           table/column name separator
# ::                 left           PostgreSQL-style typecast
# [ ]                left           array element selection
# -                  right          unary minus
# ^                  left           exponentiation
# * / %              left           multiplication, division, modulo
# + -                left           addition, subtraction
# IS                                IS TRUE, IS FALSE, IS UNKNOWN, IS NULL
# ISNULL                            test for null
# NOTNULL                           test for not null
# (any other)        left           all other native and user-defined oprs
# IN                                set membership
# BETWEEN                           range containment
# OVERLAPS                          time interval overlap
# LIKE ILIKE SIMILAR                string pattern matching
# < >                               less than, greater than
# =                  right          equality, assignment
# NOT                right          logical negation
# AND                left           logical conjunction
# OR                 left           logical disjunction

type
  SqlNodeKind* = enum ## kind of SQL abstract syntax tree
    nkNone,
    nkIdent,
    nkQuotedIdent,
    nkStringLit,
    nkBitStringLit,
    nkHexStringLit,
    nkIntegerLit,
    nkNumericLit,
    nkRaw,
    nkPlaceholder,
    nkPrimaryKey,
    nkForeignKey,
    nkNotNull,
    nkNull,

    nkStmtList,
    nkDot,
    nkDotDot,
    nkPrefix,
    nkInfix,
    nkCall,
    nkPrGroup,
    nkColumnReference,
    nkReferences,
    nkDefault,
    nkCheck,
    nkConstraint,
    nkUnique,
    nkIdentity,
    nkColumnDef,      ## name, datatype, constraints
    nkInsert,
    nkUpdate,
    nkDelete,
    nkSelect,
    nkSelectDistinct,
    nkSelectColumns,
    nkSelectPair,
    nkAsgn,
    nkFrom,
    nkFromItemPair,
    nkJoin,
    nkNaturalJoin,
    nkUsing,
    nkGroup,
    nkLimit,
    nkOffset,
    nkHaving,
    nkOrder,
    nkDesc,
    nkUnion,
    nkIntersect,
    nkExcept,
    nkColumnList,
    nkValueList,
    nkWhere,
    nkCreateTable,
    nkCreateTableIfNotExists,
    nkCreateType,
    nkCreateTypeIfNotExists,
    nkCreateIndex,
    nkCreateIndexIfNotExists,
    nkEnumDef,
    nkDrop,
    nkDropIfExists,
    nkDropTable,
    nkDropTableIfExists,
    nkDropType,
    nkDropTypeIfExists,
    nkDropIndex,
    nkDropIndexIfExists,
    nkDropView,
    nkDropViewIfExists,
    nkOnDelete,
    nkOnUpdate,
    nkDeferrable,
    nkAlterTable,
    nkAlterAddColumn,
    nkAlterDropColumn,
    nkAlterAlterColumn,
    nkAlterRenameColumn,
    nkAlterRenameTable,
    nkAlterAddConstraint,
    nkAlterSetDefault,
    nkAlterDropDefault,
    nkCase,
    nkWhen,
    nkElse,
    nkCast,
    nkWindow,
    nkWith,
    nkCte,
    nkFetch,
    nkDistinctOn,
    nkReturning,
    nkOnConflict,
    nkOnDuplicateKey,
    nkReplace,
    nkCreateView,
    nkCreateViewIfNotExists,
    nkCreateSchema,
    nkCreateSchemaIfNotExists,
    nkPragma,
    nkVacuum,
    nkAttach

const
  LiteralNodes = {
    nkIdent, nkQuotedIdent, nkStringLit, nkBitStringLit, nkHexStringLit,
    nkIntegerLit, nkNumericLit, nkPlaceholder, nkRaw
  }

type
  SqlParseError* = object of ValueError ## Invalid SQL encountered
  SqlNode* = ref SqlNodeObj ## an SQL abstract syntax tree node
  SqlNodeObj* = object      ## an SQL abstract syntax tree node
    case kind*: SqlNodeKind ## kind of syntax tree
    of LiteralNodes:
      strVal*: string       ## AST leaf: the identifier, numeric literal
                            ## string literal, etc.
    else:
      sons*: seq[SqlNode]   ## the node's children

  SqlParser* = object of SqlLexer ## SQL parser object
    tok: Token
    considerTypeParams: bool ## Determines whether type parameters (e.g., sizes in types like VARCHAR(255)) are included in the SQL AST.

proc newNode*(k: SqlNodeKind): SqlNode =
  when defined(js): # bug #14117
    case k
    of LiteralNodes:
      result = SqlNode(kind: k, strVal: "")
    else:
      result = SqlNode(kind: k, sons: @[])
  else:
    result = SqlNode(kind: k)

proc newNode*(k: SqlNodeKind, s: string): SqlNode =
  result = SqlNode(kind: k)
  result.strVal = s

proc newNode*(k: SqlNodeKind, sons: seq[SqlNode]): SqlNode =
  result = SqlNode(kind: k)
  result.sons = sons

proc len*(n: SqlNode): int =
  if n.kind in LiteralNodes:
    result = 0
  else:
    result = n.sons.len

proc `[]`*(n: SqlNode; i: int): SqlNode = n.sons[i]
proc `[]`*(n: SqlNode; i: BackwardsIndex): SqlNode = n.sons[n.len - int(i)]

proc add*(father, n: SqlNode) =
  add(father.sons, n)

proc getTok(p: var SqlParser) =
  getTok(p, p.tok)

proc sqlError(p: SqlParser, msg: string) {.noreturn.} =
  var e: ref SqlParseError
  new(e)
  e.msg = errorStr(p, msg)
  raise e

proc isKeyw(p: SqlParser, keyw: string): bool =
  result = p.tok.kind == tkIdentifier and
           cmpIgnoreCase(p.tok.literal, keyw) == 0

proc isOpr(p: SqlParser, opr: string): bool =
  result = p.tok.kind == tkOperator and
           cmpIgnoreCase(p.tok.literal, opr) == 0

proc optKeyw(p: var SqlParser, keyw: string) =
  if p.tok.kind == tkIdentifier and cmpIgnoreCase(p.tok.literal, keyw) == 0:
    getTok(p)

proc expectIdent(p: SqlParser) =
  if p.tok.kind != tkIdentifier and p.tok.kind != tkQuotedIdentifier:
    sqlError(p, "identifier expected")

proc expect(p: SqlParser, kind: TokKind) =
  if p.tok.kind != kind:
    sqlError(p, tokKindToStr[kind] & " expected")

proc eat(p: var SqlParser, kind: TokKind) =
  if p.tok.kind == kind:
    getTok(p)
  else:
    sqlError(p, tokKindToStr[kind] & " expected")

proc eat(p: var SqlParser, keyw: string) =
  if isKeyw(p, keyw):
    getTok(p)
  else:
    sqlError(p, keyw.toUpperAscii() & " expected")

proc opt(p: var SqlParser, kind: TokKind) =
  if p.tok.kind == kind: getTok(p)

proc peekTok(p: var SqlParser): Token =
  ## One-token lookahead without consuming: saves/restores lexbase state.
  let savePos = SqlLexer(p).bufpos
  let saveLine = SqlLexer(p).lineNumber
  let saveTok = p.tok
  getTok(p)
  result = p.tok
  SqlLexer(p).bufpos = savePos
  SqlLexer(p).lineNumber = saveLine
  p.tok = saveTok
  # column is derived from bufpos, no need to restore separately

proc isNextKeyw(p: var SqlParser, keyw: string): bool =
  let nxt = peekTok(p)
  result = nxt.kind == tkIdentifier and cmpIgnoreCase(nxt.literal, keyw) == 0

proc validatePlaceholder(p: SqlParser, lit: string) =
  ## Enforce strict per-driver placeholder rules. generic allows all.
  if p.dialect == generic: return
  if lit.len == 0: return
  case lit[0]
  of '$':
    if lit.len > 1 and lit[1] in {'0'..'9'}:
      if not dialectAllows(p.dialect, featPlaceholderPg):
        sqlError(p, "`$1` placeholders are only supported by the pgsql driver (got " &
          dialectName(p.dialect) & ")")
    else:
      if not dialectAllows(p.dialect, featPlaceholderNamed):
        sqlError(p, "`$name` placeholders are only supported by the sqlite driver (got " &
          dialectName(p.dialect) & ")")
  of '?':
    if not dialectAllows(p.dialect, featPlaceholderQmark):
      sqlError(p, "`?` placeholders are not supported by the " &
        dialectName(p.dialect) & " driver")
  of ':', '@':
    if not dialectAllows(p.dialect, featPlaceholderNamed):
      sqlError(p, "`" & $lit[0] & "name` placeholders are only supported by the sqlite driver (got " &
        dialectName(p.dialect) & ")")
  else: discard

proc validateDollarQuote(p: SqlParser) =
  if not dialectAllows(p.dialect, featDollarQuote):
    sqlError(p, "dollar-quoted strings are only supported by the pgsql driver (got " &
      dialectName(p.dialect) & ")")

proc readName(p: var SqlParser): SqlNode =
  if p.tok.kind == tkIdentifier:
    result = newNode(nkIdent, p.tok.literal)
    getTok(p)
  elif p.tok.kind == tkQuotedIdentifier:
    result = newNode(nkQuotedIdent, p.tok.literal)
    getTok(p)
  else:
    sqlError(p, "identifier expected")

const constraintKeywords = [
  "not", "null", "primary", "key", "unique", "default",
  "references", "check", "generated", "constraint", "collate",
  "foreign"
]

proc isConstraintKeyw(p: SqlParser): bool =
  if p.tok.kind != tkIdentifier: return false
  let low = p.tok.literal.toLowerAscii
  for kw in constraintKeywords:
    if low == kw: return true
  return false

proc parseDataType(p: var SqlParser): SqlNode =
  if isKeyw(p, "enum"):
    result = newNode(nkEnumDef)
    getTok(p)
    if p.tok.kind == tkParLe:
      getTok(p)
      # enum values are string literals
      if p.tok.kind notin {tkStringConstant, tkEscapeConstant,
          tkDollarQuotedConstant}:
        sqlError(p, "string literal expected")
      result.add(newNode(nkStringLit, p.tok.literal))
      getTok(p)
      while p.tok.kind == tkComma:
        getTok(p)
        if p.tok.kind notin {tkStringConstant, tkEscapeConstant,
            tkDollarQuotedConstant}:
          sqlError(p, "string literal expected")
        result.add(newNode(nkStringLit, p.tok.literal))
        getTok(p)
      eat(p, tkParRi)
  else:
    # General datatype: collect IDENT [ ( params ) ] [ more words ] e.g.
    # VARCHAR(255), NUMERIC(10,2), DOUBLE PRECISION, TIMESTAMP WITH TIME ZONE
    expectIdent(p)
    var dt = newStringOfCap(32)
    dt.add(p.tok.literal)
    getTok(p)
    if p.tok.kind == tkParLe:
      # balanced parens with numerics/commas
      var tmp = newNode(nkCall)
      tmp.add(newNode(nkIdent, dt))
      getTok(p)
      # allow integer params (and nested commas)
      if p.tok.kind != tkParRi:
        while true:
          if p.tok.kind == tkInteger:
            tmp.add(newNode(nkIntegerLit, p.tok.literal))
            getTok(p)
          elif p.tok.kind == tkComma:
            getTok(p)
            continue
          elif p.tok.kind == tkParRi:
            break
          else:
            # support e.g. VARCHAR(10, 2) with spaces already skipped
            sqlError(p, "integer constant expected")
          if p.tok.kind == tkComma:
            getTok(p)
            continue
          else: break
      eat(p, tkParRi)
      if p.considerTypeParams:
        return tmp
      # else fall through: keep base type name only (legacy behaviour)
      result = newNode(nkIdent, dt)
      return
    else:
      # multi-word types: keep consuming non-constraint identifiers
      # e.g. DOUBLE PRECISION, TIMESTAMP WITH TIME ZONE
      while p.tok.kind == tkIdentifier and not isConstraintKeyw(p) and
          not isReserved(p.tok.literal) or
          (p.tok.kind == tkIdentifier and
            (cmpIgnoreCase(p.tok.literal, "precision") == 0 or
             cmpIgnoreCase(p.tok.literal, "varying") == 0 or
             cmpIgnoreCase(p.tok.literal, "zone") == 0 or
             cmpIgnoreCase(p.tok.literal, "with") == 0 or
             cmpIgnoreCase(p.tok.literal, "without") == 0 or
             cmpIgnoreCase(p.tok.literal, "time") == 0)):
        # stop at clause keywords except type continuations
        let low = p.tok.literal.toLowerAscii
        if low in ["precision", "varying", "with", "without", "time", "zone"]:
          dt.add(' ')
          dt.add(p.tok.literal)
          getTok(p)
          continue
        break
      result = newNode(nkIdent, dt)

proc getPrecedence(p: SqlParser): int =
  if isOpr(p, "*") or isOpr(p, "/") or isOpr(p, "%"):
    result = 6
  elif isOpr(p, "+") or isOpr(p, "-"):
    result = 5
  elif isOpr(p, "=") or isOpr(p, "<") or isOpr(p, ">") or isOpr(p, ">=") or
       isOpr(p, "<=") or isOpr(p, "<>") or isOpr(p, "!=") or
       isOpr(p, "==") or isKeyw(p, "is") or
       isKeyw(p, "like") or isKeyw(p, "ilike") or isKeyw(p, "in"):
    if isKeyw(p, "ilike") and not dialectAllows(p.dialect, featIlike):
      # validated in parseExpr loop; keep precedence for generic path
      discard
    result = 4
  elif isKeyw(p, "and"):
    result = 3
  elif isKeyw(p, "or"):
    result = 2
  elif isKeyw(p, "between"):
    result = 1
  elif isOpr(p, "::"):
    result = 7
  elif p.tok.kind == tkOperator:
    # user-defined operator (includes ->, ->>, JSON ops):
    result = 0
  else:
    result = -1

proc parseExpr(p: var SqlParser): SqlNode {.gcsafe.}
proc parseSelect(p: var SqlParser, topLevel = true): SqlNode {.gcsafe.}
proc parseWith(p: var SqlParser, topLevel = true): SqlNode {.gcsafe.}
proc parseInsert(p: var SqlParser): SqlNode {.gcsafe.}
proc parseUpdate(p: var SqlParser): SqlNode {.gcsafe.}
proc parseDelete(p: var SqlParser): SqlNode {.gcsafe.}
proc parseReplace(p: var SqlParser): SqlNode {.gcsafe.}
proc parseParenExprList(p: var SqlParser): SqlNode {.gcsafe.}

proc parseFunctionCall(p: var SqlParser, callee: SqlNode): SqlNode =
  var args: seq[SqlNode] = @[]
  args.add(callee)
  getTok(p) # consume '('
  if p.tok.kind == tkParRi:
    getTok(p)
    return newNode(nkCall, args)
  if isKeyw(p, "distinct") or isKeyw(p, "all"):
    args.add(newNode(nkIdent, p.tok.literal.toLowerAscii()))
    getTok(p)
  while true:
    if isOpr(p, "*"):
      args.add(newNode(nkIdent, "*"))
      getTok(p)
    else:
      args.add(parseExpr(p))
    if p.tok.kind == tkComma:
      getTok(p)
      continue
    elif p.tok.kind == tkParRi:
      getTok(p)
      break
    else:
      sqlError(p, "',' or ')' expected")
  result = newNode(nkCall, args)

proc parseCase(p: var SqlParser): SqlNode =
  getTok(p) # consume CASE
  result = newNode(nkCase)
  if not isKeyw(p, "when"):
    result.add(parseExpr(p))
  while isKeyw(p, "when"):
    getTok(p)
    var w = newNode(nkWhen)
    w.add(parseExpr(p))
    if not isKeyw(p, "then"):
      sqlError(p, "THEN expected")
    getTok(p)
    w.add(parseExpr(p))
    result.add(w)
  if isKeyw(p, "else"):
    getTok(p)
    var e = newNode(nkElse)
    e.add(parseExpr(p))
    result.add(e)
  if not isKeyw(p, "end"):
    sqlError(p, "END expected")
  getTok(p)

proc parseCast(p: var SqlParser): SqlNode =
  getTok(p) # consume CAST
  if p.tok.kind != tkParLe:
    sqlError(p, "'(' expected")
  getTok(p)
  result = newNode(nkCast)
  result.add(parseExpr(p))
  if not isKeyw(p, "as"):
    sqlError(p, "AS expected")
  getTok(p)
  result.add(parseDataType(p))
  if p.tok.kind != tkParRi:
    sqlError(p, "')' expected")
  getTok(p)

proc parseWindowSpec(p: var SqlParser, target: SqlNode): SqlNode =
  # called when current token is OVER (keyword)
  if not dialectAllows(p.dialect, featWindow):
    sqlError(p, "OVER window clause is not supported by the " &
      dialectName(p.dialect) & " driver")
  getTok(p) # consume OVER
  result = newNode(nkWindow)
  result.add(target)
  if p.tok.kind == tkParLe:
    getTok(p)
    var spec = newNode(nkColumnList)
    while p.tok.kind != tkParRi and p.tok.kind != tkEof:
      if p.tok.kind == tkIdentifier and
          (cmpIgnoreCase(p.tok.literal, "partition") == 0 or
           cmpIgnoreCase(p.tok.literal, "order") == 0 or
           cmpIgnoreCase(p.tok.literal, "rows") == 0 or
           cmpIgnoreCase(p.tok.literal, "range") == 0 or
           cmpIgnoreCase(p.tok.literal, "between") == 0):
        var kwBuf = p.tok.literal.toLowerAscii
        getTok(p)
        if cmpIgnoreCase(kwBuf, "partition") == 0 and isKeyw(p, "by"):
          kwBuf.add(" by")
          getTok(p)
        elif cmpIgnoreCase(kwBuf, "order") == 0 and isKeyw(p, "by"):
          kwBuf.add(" by")
          getTok(p)
        spec.add(newNode(nkIdent, kwBuf))
        continue
      spec.add(parseExpr(p))
      if p.tok.kind == tkComma:
        getTok(p)
      # else continue to allow PARTITION BY markers
    eat(p, tkParRi)
    result.add(spec)
  elif p.tok.kind in {tkIdentifier, tkQuotedIdentifier}:
    result.add(newNode(nkIdent, p.tok.literal))
    getTok(p)
  else:
    sqlError(p, "'(' or window name expected")

proc identOrLiteral(p: var SqlParser): SqlNode =
  result = nil
  case p.tok.kind
  of tkQuotedIdentifier:
    result = newNode(nkQuotedIdent, p.tok.literal)
    getTok(p)
  of tkIdentifier:
    # B'..' / X'..' prefix already handled in lexer? keep fallback check
    # (B/X followed by string is tokenized as bit/hex; nothing to do here)
    result = newNode(nkIdent, p.tok.literal)
    getTok(p)
  of tkStringConstant, tkEscapeConstant, tkDollarQuotedConstant:
    if p.tok.kind == tkDollarQuotedConstant:
      validateDollarQuote(p)
    result = newNode(nkStringLit, p.tok.literal)
    getTok(p)
  of tkBitStringConstant:
    result = newNode(nkBitStringLit, p.tok.literal)
    getTok(p)
  of tkHexStringConstant:
    result = newNode(nkHexStringLit, p.tok.literal)
    getTok(p)
  of tkInteger:
    result = newNode(nkIntegerLit, p.tok.literal)
    getTok(p)
  of tkNumeric:
    result = newNode(nkNumericLit, p.tok.literal)
    getTok(p)
  of tkPlaceholder:
    validatePlaceholder(p, p.tok.literal)
    result = newNode(nkPlaceholder, p.tok.literal)
    getTok(p)
  of tkParLe:
    getTok(p)
    # subquery vs grouped expr: peek for SELECT/WITH
    if isKeyw(p, "select") or isKeyw(p, "with"):
      let sub =
        if isKeyw(p, "with"): parseWith(p, false)
        else: parseSelect(p, false)
      if p.tok.kind != tkParRi:
        sqlError(p, "')' expected")
      getTok(p)
      result = newNode(nkPrGroup)
      result.add(sub)
    else:
      result = newNode(nkPrGroup)
      while true:
        result.add(parseExpr(p))
        if p.tok.kind != tkComma: break
        getTok(p)
      eat(p, tkParRi)
  else:
    if p.tok.kind == tkOperator and p.tok.literal == "*":
      result = newNode(nkIdent, "*")
      getTok(p)
    else:
      sqlError(p, "expression expected")

proc primary(p: var SqlParser): SqlNode =
  # CASE / CAST / EXISTS are keyword-led primaries.
  if isKeyw(p, "case"):
    result = parseCase(p)
    if isKeyw(p, "over"):
      result = parseWindowSpec(p, result)
    return result
  if isKeyw(p, "cast"):
    # need to check next is '(' via peek
    let nxt = peekTok(p)
    if nxt.kind == tkParLe:
      result = parseCast(p)
      if isKeyw(p, "over"):
        result = parseWindowSpec(p, result)
      return result
  if isKeyw(p, "exists"):
    let nxt = peekTok(p)
    if nxt.kind == tkParLe:
      getTok(p) # consume EXISTS
      getTok(p) # consume '('
      if not (isKeyw(p, "select") or isKeyw(p, "with")):
        sqlError(p, "SELECT expected")
      let sub =
        if isKeyw(p, "with"): parseWith(p, false)
        else: parseSelect(p, false)
      eat(p, tkParRi)
      result = newNode(nkCall, @[newNode(nkIdent, "exists"),
        newNode(nkPrGroup, @[sub])])
      if isKeyw(p, "over"):
        result = parseWindowSpec(p, result)
      return result
  if (p.tok.kind == tkOperator and (p.tok.literal == "+" or p.tok.literal ==
      "-" or p.tok.literal == "~")) or isKeyw(p, "not"):
    # Prefix, but NOT could also be part of NOT LIKE etc. in infix position.
    # Here at primary start it is always prefix.
    let opLit = if isKeyw(p, "not"): "not" else: p.tok.literal
    result = newNode(nkPrefix)
    result.add(newNode(nkIdent, opLit))
    getTok(p)
    result.add(primary(p))
    return
  result = identOrLiteral(p)
  while true:
    case p.tok.kind
    of tkParLe:
      result = parseFunctionCall(p, result)
    of tkDot:
      getTok(p)
      var a = result
      if p.tok.kind == tkDot:
        getTok(p)
        result = newNode(nkDotDot)
      else:
        result = newNode(nkDot)
      result.add(a)
      if isOpr(p, "*"):
        result.add(newNode(nkIdent, "*"))
      elif p.tok.kind in {tkIdentifier, tkQuotedIdentifier}:
        result.add(newNode(nkIdent, p.tok.literal))
      else:
        sqlError(p, "identifier expected")
      getTok(p)
    else: break
  if isKeyw(p, "over"):
    result = parseWindowSpec(p, result)

proc lowestExprAux(p: var SqlParser, v: out SqlNode, limit: int): int =
  var
    v2, node, opNode: SqlNode
  # handle prefix NOT / unary at this level too (for recursion)
  if isKeyw(p, "not") or (p.tok.kind == tkOperator and
      (p.tok.literal == "+" or p.tok.literal == "-" or p.tok.literal == "~")):
    # only treat as prefix if we are at expression start; lowestExprAux is
    # always called at expression start for right-hand sides, so ok.
    # To avoid double-handling with primary(), only handle NOT here when
    # primary would have already handled it? primary handles it, so skip.
    discard
  v = primary(p) # expand while operators have priorities higher than 'limit'
  var opPred = getPrecedence(p)
  # adjust for multi-token ops: IS NOT, NOT LIKE/ILIKE/IN/BETWEEN
  # compute effective precedence/operator without consuming yet
  result = opPred
  while true:
    var opStr = ""
    var prec = -1
    var consume = 0
    if p.tok.kind == tkOperator:
      if p.tok.literal == "::":
        if not dialectAllows(p.dialect, featCastOperator):
          sqlError(p, "`::` cast operator is only supported by the pgsql driver (got " &
            dialectName(p.dialect) & "); use CAST(x AS type) instead")
        # postfix cast: right side is type name, not full expr
        prec = 7
        if prec < limit + 1 and not (prec > limit):
          break
        # handle immediately
        getTok(p)
        var typeName = ""
        if p.tok.kind in {tkIdentifier, tkQuotedIdentifier}:
          typeName.add(p.tok.literal)
          getTok(p)
          if p.tok.kind == tkParLe:
            typeName.add('(')
            getTok(p)
            while p.tok.kind != tkParRi and p.tok.kind != tkEof:
              typeName.add(p.tok.literal)
              getTok(p)
            typeName.add(')')
            if p.tok.kind == tkParRi: getTok(p)
        else:
          sqlError(p, "type name expected")
        var castNode = newNode(nkInfix)
        castNode.add(newNode(nkIdent, "::"))
        castNode.add(v)
        castNode.add(newNode(nkIdent, typeName))
        v = castNode
        opPred = getPrecedence(p)
        result = opPred
        continue
      else:
        opStr = p.tok.literal
        prec = getPrecedence(p)
        consume = 1
    elif p.tok.kind == tkIdentifier:
      let low = p.tok.literal.toLowerAscii
      if low == "is":
        if isNextKeyw(p, "not"):
          opStr = "is not"
          prec = getPrecedence(p) # is => 4
          consume = 2
        else:
          opStr = "is"
          prec = 4
          consume = 1
      elif low == "and" or low == "or":
        opStr = low
        prec = getPrecedence(p)
        consume = 1
      elif low == "in" or low == "like" or low == "between":
        opStr = low
        prec = 3
        if low == "between": prec = 1
        consume = 1
      elif low == "ilike":
        if not dialectAllows(p.dialect, featIlike):
          sqlError(p, "ILIKE is only supported by the pgsql driver (got " &
            dialectName(p.dialect) & "); use LIKE instead")
        opStr = low
        prec = 3
        consume = 1
      elif low == "not":
        # NOT LIKE / NOT ILIKE / NOT IN / NOT BETWEEN as combined infix
        let nxt = peekTok(p)
        if nxt.kind == tkIdentifier:
          let nlow = nxt.literal.toLowerAscii
          if nlow in ["like", "in", "between"]:
            opStr = "not " & nlow
            prec = 3
            if nlow == "between": prec = 1
            consume = 2
          elif nlow == "ilike":
            if not dialectAllows(p.dialect, featIlike):
              sqlError(p, "ILIKE is only supported by the pgsql driver (got " &
                dialectName(p.dialect) & "); use LIKE instead")
            opStr = "not ilike"
            prec = 3
            consume = 2
          else:
            break
        else:
          break
      else:
        break
    else:
      break
    if prec <= limit or prec == 0 and limit >= 0:
      # prec==0 user ops bind tighter than limit -1 but not higher limits
      if not (prec > limit):
        break
    if consume == 0:
      break
    for i in 0 ..< consume:
      getTok(p)
    node = newNode(nkInfix)
    opNode = newNode(nkIdent, opStr.toLowerAscii())
    discard lowestExprAux(p, v2, prec)
    node.add(opNode)
    node.add(v)
    node.add(v2)
    v = node
    opPred = getPrecedence(p)
    result = opPred
    # handle IS NOT already consumed; loop continues

proc parseExpr(p: var SqlParser): SqlNode =
  discard lowestExprAux(p, result, -1)

proc parseTableName(p: var SqlParser): SqlNode =
  expectIdent(p)
  result = primary(p)

proc parseColumnReference(p: var SqlParser): SqlNode =
  result = parseTableName(p)
  if p.tok.kind == tkParLe:
    getTok(p)
    var a = result
    result = newNode(nkColumnReference)
    result.add(a)
    result.add(parseTableName(p))
    while p.tok.kind == tkComma:
      getTok(p)
      result.add(parseTableName(p))
    eat(p, tkParRi)

proc parseCheck(p: var SqlParser): SqlNode =
  getTok(p)
  result = newNode(nkCheck)
  result.add(parseExpr(p))

proc parseConstraint(p: var SqlParser): SqlNode =
  getTok(p) # consume CONSTRAINT
  result = newNode(nkConstraint)
  expectIdent(p)
  result.add(newNode(nkIdent, p.tok.literal))
  getTok(p)
  # named table constraint body
  if isKeyw(p, "primary"):
    getTok(p)
    eat(p, "key")
    var pk = newNode(nkPrimaryKey)
    if p.tok.kind == tkParLe:
      pk.add(parseParenExprList(p))
    result.add(pk)
  elif isKeyw(p, "unique"):
    getTok(p)
    var uq = newNode(nkUnique)
    if p.tok.kind == tkParLe:
      uq.add(parseParenExprList(p))
    elif isKeyw(p, "key"):
      getTok(p)
      if p.tok.kind == tkParLe:
        uq.add(parseParenExprList(p))
    result.add(uq)
  elif isKeyw(p, "foreign") or isKeyw(p, "references"):
    if isKeyw(p, "foreign"):
      getTok(p)
      eat(p, "key")
    var fk = newNode(nkForeignKey)
    if p.tok.kind == tkParLe:
      fk.add(parseParenExprList(p))
    eat(p, "references")
    fk.add(parseTableName(p))
    if p.tok.kind == tkParLe:
      fk.add(parseParenExprList(p))
    result.add(fk)
  elif isKeyw(p, "check"):
    result.add(parseCheck(p))
  else:
    optKeyw(p, "check")
    # fallback: CHECK expr or generic expr
    if p.tok.kind == tkParLe or p.tok.kind in {tkIdentifier,
        tkQuotedIdentifier, tkInteger, tkNumeric, tkStringConstant}:
      result.add(parseExpr(p))
    else:
      result.add(parseExpr(p))

proc parseParIdentList(p: var SqlParser, father: SqlNode) =
  eat(p, tkParLe)
  while true:
    expectIdent(p)
    father.add(newNode(nkIdent, p.tok.literal))
    getTok(p)
    if p.tok.kind != tkComma: break
    getTok(p)
  eat(p, tkParRi)

proc parseParenExprList(p: var SqlParser): SqlNode =
  eat(p, tkParLe)
  result = newNode(nkColumnList)
  while true:
    result.add(parseExpr(p))
    if p.tok.kind != tkComma: break
    getTok(p)
  eat(p, tkParRi)

proc parseColumnConstraints(p: var SqlParser, result: SqlNode) =
  while true:
    if isKeyw(p, "default"):
      getTok(p)
      var n = newNode(nkDefault)
      n.add(parseExpr(p))
      result.add(n)
    elif isKeyw(p, "references"):
      getTok(p)
      var n = newNode(nkReferences)
      n.add(parseTableName(p))
      if p.tok.kind == tkParLe:
        n.add(parseParenExprList(p))
      # ON DELETE / ON UPDATE actions
      while isKeyw(p, "on"):
        getTok(p)
        if isKeyw(p, "delete"):
          getTok(p)
          var action = ""
          if isKeyw(p, "no"):
            getTok(p)
            eat(p, "action")
            action = "no action"
          elif isKeyw(p, "restrict"):
            action = "restrict"; getTok(p)
          elif isKeyw(p, "cascade"):
            action = "cascade"; getTok(p)
          elif isKeyw(p, "set"):
            getTok(p)
            if isKeyw(p, "null"):
              action = "set null"; getTok(p)
            elif isKeyw(p, "default"):
              action = "set default"; getTok(p)
            else: sqlError(p, "NULL or DEFAULT expected")
          else: sqlError(p, "action expected")
          n.add(newNode(nkOnDelete, @[newNode(nkIdent, action)]))
          continue
        elif isKeyw(p, "update"):
          getTok(p)
          var action = ""
          if isKeyw(p, "no"):
            getTok(p)
            eat(p, "action")
            action = "no action"
          elif isKeyw(p, "restrict"):
            action = "restrict"; getTok(p)
          elif isKeyw(p, "cascade"):
            action = "cascade"; getTok(p)
          elif isKeyw(p, "set"):
            getTok(p)
            if isKeyw(p, "null"):
              action = "set null"; getTok(p)
            elif isKeyw(p, "default"):
              action = "set default"; getTok(p)
            else: sqlError(p, "NULL or DEFAULT expected")
          else: sqlError(p, "action expected")
          n.add(newNode(nkOnUpdate, @[newNode(nkIdent, action)]))
          continue
        else:
          sqlError(p, "DELETE or UPDATE expected")
      if (isKeyw(p, "not") and isNextKeyw(p, "deferrable")) or
          isKeyw(p, "deferrable"):
        var defNode: SqlNode
        if isKeyw(p, "not"):
          getTok(p); getTok(p) # NOT DEFERRABLE
          defNode = newNode(nkDeferrable, @[newNode(nkIdent, "not deferrable")])
        else:
          getTok(p)
          defNode = newNode(nkDeferrable, @[newNode(nkIdent, "deferrable")])
        if isKeyw(p, "initially"):
          getTok(p)
          if isKeyw(p, "deferred"):
            defNode.add(newNode(nkIdent, "initially deferred")); getTok(p)
          elif isKeyw(p, "immediate"):
            defNode.add(newNode(nkIdent, "initially immediate")); getTok(p)
        n.add(defNode)
      result.add(n)
    elif isKeyw(p, "not"):
      getTok(p)
      eat(p, "null")
      result.add(newNode(nkNotNull))
    elif isKeyw(p, "null"):
      getTok(p)
      result.add(newNode(nkNull))
    elif isKeyw(p, "generated"):
      getTok(p)
      if isKeyw(p, "always") or isKeyw(p, "by"):
        getTok(p)
      if isKeyw(p, "as"):
        getTok(p)
      if isKeyw(p, "identity"):
        getTok(p)
        result.add(newNode(nkIdentity))
      else:
        continue
    elif isKeyw(p, "identity"):
      getTok(p)
      result.add(newNode(nkIdentity))
    elif isKeyw(p, "primary"):
      getTok(p)
      eat(p, "key")
      result.add(newNode(nkPrimaryKey))
    elif isKeyw(p, "check"):
      result.add(parseCheck(p))
    elif isKeyw(p, "constraint"):
      result.add(parseConstraint(p))
    elif isKeyw(p, "unique"):
      getTok(p)
      result.add(newNode(nkUnique))
    elif isKeyw(p, "collate"):
      # COLLATE name: store as raw ident constraint-ish
      getTok(p)
      if p.tok.kind in {tkIdentifier, tkQuotedIdentifier}:
        var cn = newNode(nkRaw, p.tok.literal)
        getTok(p)
        result.add(cn)
      else:
        sqlError(p, "identifier expected")
    else:
      break

proc parseColumnDef(p: var SqlParser): SqlNode =
  expectIdent(p)
  result = newNode(nkColumnDef)
  result.add(newNode(nkIdent, p.tok.literal))
  getTok(p)
  result.add(parseDataType(p))
  parseColumnConstraints(p, result)

proc parseIfNotExists(p: var SqlParser, k: SqlNodeKind): SqlNode =
  getTok(p)
  if isKeyw(p, "if"):
    getTok(p)
    eat(p, "not")
    eat(p, "exists")
    result = newNode(succ(k))
  else:
    result = newNode(k)

proc parseTableConstraint(p: var SqlParser): SqlNode =
  if isKeyw(p, "primary"):
    getTok(p)
    eat(p, "key")
    result = newNode(nkPrimaryKey)
    if p.tok.kind == tkParLe:
      result.add(parseParenExprList(p))
    else:
      parseParIdentList(p, result)
  elif isKeyw(p, "foreign"):
    getTok(p)
    eat(p, "key")
    result = newNode(nkForeignKey)
    if p.tok.kind == tkParLe:
      result.add(parseParenExprList(p))
    else:
      parseParIdentList(p, result)
    eat(p, "references")
    var m = newNode(nkReferences)
    m.add(parseColumnReference(p))
    result.add(m)
  elif isKeyw(p, "unique"):
    getTok(p)
    if isKeyw(p, "key"):
      getTok(p)
    result = newNode(nkUnique)
    if p.tok.kind == tkParLe:
      # try expr list (supports UNIQUE (a, b))
      result.add(parseParenExprList(p))
  elif isKeyw(p, "check"):
    result = parseCheck(p)
  elif isKeyw(p, "constraint"):
    result = parseConstraint(p)
  else:
    sqlError(p, "column definition expected")

proc parseUnique(p: var SqlParser): SqlNode =
  # UNIQUE [KEY] [(cols)] as table constraint
  getTok(p) # consume UNIQUE
  if isKeyw(p, "key"):
    getTok(p)
  result = newNode(nkUnique)
  if p.tok.kind == tkParLe:
    result.add(parseParenExprList(p))

proc parseTableDef(p: var SqlParser): SqlNode =
  result = parseIfNotExists(p, nkCreateTable)
  expectIdent(p)
  result.add(newNode(nkIdent, p.tok.literal))
  getTok(p)
  if p.tok.kind == tkParLe:
    getTok(p)
    while p.tok.kind != tkParRi:
      if isKeyw(p, "constraint"):
        result.add parseConstraint(p)
      elif isKeyw(p, "primary") or isKeyw(p, "foreign"):
        result.add parseTableConstraint(p)
      elif isKeyw(p, "unique"):
        result.add parseUnique(p)
      elif isKeyw(p, "check"):
        result.add parseCheck(p)
      elif p.tok.kind == tkIdentifier or p.tok.kind == tkQuotedIdentifier:
        # could be column def; but if next is constraint-like at table level?
        # Heuristic: parse as column def (parseColumnDef expects type after name)
        result.add(parseColumnDef(p))
      else:
        result.add(parseTableConstraint(p))
      if p.tok.kind != tkComma: break
      getTok(p)
    eat(p, tkParRi)
    # table options: WITHOUT ROWID / STRICT (sqlite) / ENGINE=... (mysql)
    if isKeyw(p, "without"):
      getTok(p)
      if not isKeyw(p, "rowid"):
        sqlError(p, "ROWID expected")
      getTok(p)
      result.add(newNode(nkIdent, "without rowid"))
    if isKeyw(p, "strict"):
      getTok(p)
      result.add(newNode(nkIdent, "strict"))
    if isKeyw(p, "engine"):
      getTok(p)
      if isOpr(p, "="):
        getTok(p)
      if p.tok.kind in {tkIdentifier, tkQuotedIdentifier}:
        result.add(newNode(nkIdent, "engine=" & p.tok.literal))
        getTok(p)
    # skip additional crap after 'create table (...) crap;'
    while p.tok.kind notin {tkSemicolon, tkEof}:
      # stop at clause that starts next statement? just skip
      if p.tok.kind == tkIdentifier and isReserved(p.tok.literal) and
          cmpIgnoreCase(p.tok.literal, "without") != 0 and
          cmpIgnoreCase(p.tok.literal, "strict") != 0 and
          cmpIgnoreCase(p.tok.literal, "engine") != 0:
        # likely start of nothing? keep skipping to semicolon for compat
        getTok(p)
      else:
        getTok(p)

proc parseTypeDef(p: var SqlParser): SqlNode =
  result = parseIfNotExists(p, nkCreateType)
  expectIdent(p)
  result.add(newNode(nkIdent, p.tok.literal))
  getTok(p)
  eat(p, "as")
  result.add(parseDataType(p))

proc parseWhere(p: var SqlParser): SqlNode =
  getTok(p)
  result = newNode(nkWhere)
  result.add(parseExpr(p))

proc parseJoinType(p: var SqlParser): SqlNode =
  ## parse [ INNER ] JOIN | ( LEFT | RIGHT | FULL ) [ OUTER ] JOIN
  if isKeyw(p, "inner"):
    getTok(p)
    eat(p, "join")
    return newNode(nkIdent, "inner")
  elif isKeyw(p, "join"):
    getTok(p)
    return newNode(nkIdent, "")
  elif isKeyw(p, "cross"):
    getTok(p)
    eat(p, "join")
    return newNode(nkIdent, "cross")
  elif isKeyw(p, "left") or isKeyw(p, "full") or isKeyw(p, "right"):
    var joinType = newNode(nkIdent, p.tok.literal.toLowerAscii())
    getTok(p)
    optKeyw(p, "outer")
    eat(p, "join")
    return joinType
  else:
    sqlError(p, "join type expected")

proc parseFromItem(p: var SqlParser): SqlNode =
  result = newNode(nkFromItemPair)
  var expectAs = true
  if p.tok.kind == tkParLe:
    getTok(p)
    if isKeyw(p, "select") or isKeyw(p, "with"):
      let sub =
        if isKeyw(p, "with"): parseWith(p, false)
        else: parseSelect(p, false)
      result.add(newNode(nkPrGroup, @[sub]))
      eat(p, tkParRi)
    else:
      result = parseFromItem(p)
      expectAs = false
      eat(p, tkParRi)
  else:
    # table name or expression (keep legacy: parseExpr for tables)
    result.add(parseExpr(p))
  if expectAs and isKeyw(p, "as"):
    getTok(p)
    result.add(parseExpr(p))
  elif expectAs and p.tok.kind == tkIdentifier and not isReserved(p.tok.literal):
    # implicit alias without AS (e.g. FROM t AS t, FROM t t)
    result.add(parseExpr(p))
  while true:
    if isKeyw(p, "cross"):
      var join = newNode(nkJoin)
      join.add(newNode(nkIdent, "cross"))
      join.add(result)
      getTok(p)
      eat(p, "join")
      join.add(parseFromItem(p))
      if isKeyw(p, "on") or isKeyw(p, "using"):
        sqlError(p, "ON/USING not allowed for CROSS JOIN")
      result = join
    elif isKeyw(p, "natural"):
      var join = newNode(nkNaturalJoin)
      getTok(p)
      join.add(parseJoinType(p))
      join.add(result)
      join.add(parseFromItem(p))
      if isKeyw(p, "on") or isKeyw(p, "using"):
        sqlError(p, "ON/USING not allowed for NATURAL JOIN")
      result = join
    elif isKeyw(p, "inner") or isKeyw(p, "join") or isKeyw(p, "left") or
        iskeyw(p, "full") or isKeyw(p, "right") or isKeyw(p, "outer"):
      var join = newNode(nkJoin)
      join.add(parseJoinType(p))
      join.add(result)
      join.add(parseFromItem(p))
      if isKeyw(p, "on"):
        getTok(p)
        join.add(parseExpr(p))
      elif isKeyw(p, "using"):
        getTok(p)
        var n = newNode(nkUsing)
        parseParIdentList(p, n)
        join.add n
      else:
        sqlError(p, "ON or USING expected")
      result = join
    else:
      break

proc parseIndexDef(p: var SqlParser): SqlNode =
  var isUnique = false
  if isKeyw(p, "unique"):
    # CREATE UNIQUE INDEX: UNIQUE already consumed? parseStmt consumes it,
    # but also handle direct UNIQUE here for ALTER-less path.
    isUnique = true
    getTok(p)
  result = parseIfNotExists(p, nkCreateIndex)
  if isUnique:
    result.add(newNode(nkUnique))
  if isKeyw(p, "primary"):
    getTok(p)
    eat(p, "key")
    result.add(newNode(nkPrimaryKey))
  else:
    expectIdent(p)
    result.add(newNode(nkIdent, p.tok.literal))
    getTok(p)
  eat(p, "on")
  expectIdent(p)
  result.add(newNode(nkIdent, p.tok.literal))
  getTok(p)
  eat(p, tkParLe)
  # column list as exprs (support ASC/DESC via parseExpr)
  var cols = newNode(nkColumnList)
  while true:
    cols.add(parseExpr(p))
    if p.tok.kind != tkComma: break
    getTok(p)
  result.add(cols)
  eat(p, tkParRi)
  if isKeyw(p, "where"):
    result.add(parseWhere(p))

proc parseValueList(p: var SqlParser): SqlNode =
  eat(p, "values")
  result = newNode(nkValueList)
  while true:
    if p.tok.kind != tkParLe:
      sqlError(p, "'(' expected")
    getTok(p)
    var row = newNode(nkColumnList)
    while true:
      row.add(parseExpr(p))
      if p.tok.kind == tkComma:
        getTok(p)
        continue
      elif p.tok.kind == tkParRi:
        break
      else:
        sqlError(p, "',' or ')' expected")
    getTok(p) # consume ')'
    result.add(row)
    if p.tok.kind == tkComma:
      # multi-row: VALUES (...), (...) – next must be '('
      # peek: if next after comma is '(' then continue as multi-row,
      # else break (comma belongs to outer? no, VALUES rows only)
      getTok(p)
      if p.tok.kind == tkParLe:
        continue
      else:
        sqlError(p, "'(' expected")
    break

proc parseInsert(p: var SqlParser): SqlNode =
  getTok(p) # consume INSERT
  result = newNode(nkInsert)
  # SQLite: INSERT OR conflict-algorithm INTO
  if isKeyw(p, "or"):
    getTok(p)
    if p.tok.kind notin {tkIdentifier}:
      sqlError(p, "conflict algorithm expected")
    let algo = p.tok.literal.toLowerAscii
    if algo notin ["ignore", "replace", "abort", "fail", "rollback"]:
      sqlError(p, "conflict algorithm expected")
    if p.dialect notin {sqlite, generic}:
      sqlError(p, "INSERT OR ... is only supported by the sqlite driver (got " &
        dialectName(p.dialect) & ")")
    result.add(newNode(nkIdent, "or " & algo))
    getTok(p)
  eat(p, "into")
  expectIdent(p)
  result.add(newNode(nkIdent, p.tok.literal))
  getTok(p)
  if p.tok.kind == tkParLe:
    var n = newNode(nkColumnList)
    parseParIdentList(p, n)
    result.add n
  else:
    result.add(newNode(nkNone))
  if isKeyw(p, "default"):
    getTok(p)
    eat(p, "values")
    result.add(newNode(nkDefault))
  elif isKeyw(p, "values"):
    let vl = parseValueList(p)
    # backward compat: single row flat ValueList of exprs
    if vl.len == 1:
      var flat = newNode(nkValueList)
      for e in vl[0].sons:
        flat.add(e)
      result.add(flat)
    else:
      result.add(vl)
  elif isKeyw(p, "select") or isKeyw(p, "with"):
    if isKeyw(p, "with"):
      result.add(parseWith(p, false))
    else:
      result.add(parseSelect(p, false))
  else:
    sqlError(p, "VALUES/SELECT expected")
  # Upserts
  if isKeyw(p, "on"):
    let nxt = peekTok(p)
    if nxt.kind == tkIdentifier and cmpIgnoreCase(nxt.literal, "conflict") == 0:
      if not dialectAllows(p.dialect, featOnConflict):
        sqlError(p, "ON CONFLICT is not supported by the " &
          dialectName(p.dialect) & " driver")
      getTok(p); getTok(p) # ON CONFLICT
      var oc = newNode(nkOnConflict)
      if p.tok.kind == tkParLe:
        oc.add(parseParenExprList(p))
      if isKeyw(p, "where"):
        oc.add(parseWhere(p))
      if isKeyw(p, "do"):
        getTok(p)
        if isKeyw(p, "nothing"):
          oc.add(newNode(nkIdent, "do nothing"))
          getTok(p)
        elif isKeyw(p, "update"):
          getTok(p)
          eat(p, "set")
          var assigns = newNode(nkSelectColumns)
          while true:
            var left = primary(p)
            if not isOpr(p, "="):
              sqlError(p, "'=' expected")
            getTok(p)
            var right = parseExpr(p)
            assigns.add(newNode(nkAsgn, @[left, right]))
            if p.tok.kind == tkComma:
              getTok(p)
              continue
            break
          oc.add(assigns)
          if isKeyw(p, "where"):
            oc.add(parseWhere(p))
        else:
          sqlError(p, "NOTHING/UPDATE expected")
      result.add(oc)
    elif nxt.kind == tkIdentifier and cmpIgnoreCase(nxt.literal, "duplicate") == 0:
      if not dialectAllows(p.dialect, featOnDuplicateKey):
        sqlError(p, "ON DUPLICATE KEY UPDATE is only supported by the mysql driver (got " &
          dialectName(p.dialect) & ")")
      getTok(p); getTok(p) # ON DUPLICATE
      eat(p, "key")
      eat(p, "update")
      var od = newNode(nkOnDuplicateKey)
      while true:
        var left = primary(p)
        if not isOpr(p, "="):
          sqlError(p, "'=' expected")
        getTok(p)
        od.add(newNode(nkAsgn, @[left, parseExpr(p)]))
        if p.tok.kind == tkComma:
          getTok(p)
          continue
        break
      result.add(od)
  if isKeyw(p, "returning"):
    if not dialectAllows(p.dialect, featReturning):
      sqlError(p, "RETURNING is not supported by the " &
        dialectName(p.dialect) & " driver")
    getTok(p)
    var ret = newNode(nkReturning)
    if isOpr(p, "*"):
      ret.add(newNode(nkIdent, "*"))
      getTok(p)
    else:
      while true:
        ret.add(parseExpr(p))
        if p.tok.kind == tkComma:
          getTok(p)
          continue
        break
    result.add(ret)

proc parseReplace(p: var SqlParser): SqlNode =
  getTok(p) # consume REPLACE
  if not dialectAllows(p.dialect, featReplaceInto):
    sqlError(p, "REPLACE INTO is not supported by the " &
      dialectName(p.dialect) & " driver")
  result = newNode(nkReplace)
  eat(p, "into")
  expectIdent(p)
  result.add(newNode(nkIdent, p.tok.literal))
  getTok(p)
  if p.tok.kind == tkParLe:
    var cols = newNode(nkColumnList)
    parseParIdentList(p, cols)
    result.add(cols)
  if isKeyw(p, "values"):
    result.add(parseValueList(p))
  elif isKeyw(p, "select") or isKeyw(p, "with"):
    if isKeyw(p, "with"):
      result.add(parseWith(p, false))
    else:
      result.add(parseSelect(p, false))
  elif isKeyw(p, "default"):
    getTok(p)
    eat(p, "values")
    result.add(newNode(nkIdent, "default values"))
  else:
    sqlError(p, "VALUES/SELECT expected")

proc parseUpdate(p: var SqlParser): SqlNode =
  getTok(p) # consume UPDATE
  result = newNode(nkUpdate)
  if isKeyw(p, "only"):
    if p.dialect in {mysql, sqlite}:
      sqlError(p, "ONLY is only supported by the pgsql driver (got " &
        dialectName(p.dialect) & ")")
    getTok(p)
    if p.tok.kind == tkParLe:
      getTok(p)
      expectIdent(p)
      result.add(newNode(nkIdent, p.tok.literal))
      getTok(p)
      eat(p, tkParRi)
      # mark ONLY? store as prefix in table name for compat: keep simple
  expectIdent(p)
  result.add(primary(p))
  # optional alias: AS alias or implicit (must not be SET/reserved)
  if isKeyw(p, "as"):
    getTok(p)
    expectIdent(p)
    var aliasNode = newNode(nkIdent, p.tok.literal)
    getTok(p)
    # insert alias as second son to preserve backward compat detection
    # old shape: [table, asgn..., where]; new with alias: [table, alias, asgn..., where]
    result.add(aliasNode)
  elif p.tok.kind == tkIdentifier and not isReserved(p.tok.literal) and
      cmpIgnoreCase(p.tok.literal, "set") != 0:
    var aliasNode = newNode(nkIdent, p.tok.literal)
    getTok(p)
    result.add(aliasNode)
  eat(p, "set")
  # determine if alias present: if second son is nkIdent (alias) vs nkAsgn
  while true:
    var a = newNode(nkAsgn)
    # left can be dotted: use primary
    var left = primary(p)
    a.add(left)
    if isOpr(p, "="): getTok(p)
    else: sqlError(p, "= expected")
    a.add(parseExpr(p))
    result.add(a)
    if p.tok.kind != tkComma: break
    getTok(p)
  # optional FROM (Postgres-style)
  if isKeyw(p, "from"):
    var f = newNode(nkFrom)
    getTok(p)
    f.add(parseFromItem(p))
    while true:
      if p.tok.kind == tkComma:
        getTok(p)
        f.add(parseFromItem(p))
        continue
      elif isKeyw(p, "join") or isKeyw(p, "inner") or isKeyw(p, "left") or
          isKeyw(p, "right") or isKeyw(p, "full") or isKeyw(p, "cross") or
          isKeyw(p, "natural") or isKeyw(p, "outer"):
        # reuse join handling via parseFromItem continuation? simplified:
        # parse next join as part of FROM by creating join node manually
        # To avoid duplication, break and let generic handling? For now,
        # parse as additional FROM items via parseFromItem loop above already
        # handles first; joins after FROM need manual:
        break
      else: break
    # Actually re-parse FROM with joins properly: we already have first item,
    # now handle joins following it by extending last handling:
    # (simple: if next is join keyword, parse join chain)
    # We handle by converting f's last item + joins into join nodes:
    # For simplicity, if join keywords follow, parse them here:
    while isKeyw(p, "join") or isKeyw(p, "inner") or isKeyw(p, "left") or
        isKeyw(p, "right") or isKeyw(p, "full") or isKeyw(p, "cross") or
        isKeyw(p, "natural") or isKeyw(p, "outer"):
      # build join using last FROM item as left? This is approximate;
      # full fidelity requires restructuring, but keep: add join nodes
      var leftItem = f[^1]
      # remove last, create join
      discard f.sons.pop()
      var jt: SqlNode
      if isKeyw(p, "cross"):
        getTok(p); eat(p, "join")
        jt = newNode(nkJoin)
        jt.add(newNode(nkIdent, "cross"))
        jt.add(leftItem)
        jt.add(parseFromItem(p))
      elif isKeyw(p, "natural"):
        getTok(p)
        jt = newNode(nkNaturalJoin)
        jt.add(parseJoinType(p))
        jt.add(leftItem)
        jt.add(parseFromItem(p))
      else:
        jt = newNode(nkJoin)
        jt.add(parseJoinType(p))
        jt.add(leftItem)
        jt.add(parseFromItem(p))
        if isKeyw(p, "on"):
          getTok(p)
          jt.add(parseExpr(p))
        elif isKeyw(p, "using"):
          getTok(p)
          var n = newNode(nkUsing)
          parseParIdentList(p, n)
          jt.add(n)
        else:
          sqlError(p, "ON or USING expected")
      f.add(jt)
    result.add(f)
  if isKeyw(p, "where"):
    result.add(parseWhere(p))
  else:
    # preserve legacy nkNone when no WHERE and no extras (for old tests)
    # if extras follow, we still need a where/none marker for legacy renderer?
    # New renderer handles missing where, but old tests expect nkNone.
    # Add nkNone only if no further clauses; else omit.
    if not (isKeyw(p, "order") or isKeyw(p, "limit") or isKeyw(p, "returning")):
      result.add(newNode(nkNone))
  if isKeyw(p, "order"):
    if p.dialect == pgsql:
      sqlError(p, "UPDATE ORDER BY is not supported by the pgsql driver")
    getTok(p)
    eat(p, "by")
    var orderNode = newNode(nkOrder)
    while true:
      orderNode.add(parseExpr(p))
      if p.tok.kind != tkComma: break
      getTok(p)
    result.add(orderNode)
  if isKeyw(p, "limit"):
    if p.dialect == pgsql:
      sqlError(p, "UPDATE LIMIT is not supported by the pgsql driver")
    getTok(p)
    var lim = newNode(nkLimit)
    if p.tok.kind == tkInteger:
      lim.add(newNode(nkIntegerLit, p.tok.literal))
      getTok(p)
    elif p.tok.kind == tkPlaceholder:
      validatePlaceholder(p, p.tok.literal)
      lim.add(newNode(nkPlaceholder, p.tok.literal))
      getTok(p)
    result.add(lim)
  if isKeyw(p, "returning"):
    if not dialectAllows(p.dialect, featReturning):
      sqlError(p, "RETURNING is not supported by the " &
        dialectName(p.dialect) & " driver")
    getTok(p)
    var ret = newNode(nkReturning)
    if isOpr(p, "*"):
      ret.add(newNode(nkIdent, "*"))
      getTok(p)
    else:
      while true:
        ret.add(parseExpr(p))
        if p.tok.kind == tkComma:
          getTok(p)
          continue
        break
    result.add(ret)

proc parseDelete(p: var SqlParser): SqlNode =
  getTok(p) # consume DELETE
  if isOpr(p, "*"):
    getTok(p)
  result = newNode(nkDelete)
  eat(p, "from")
  result.add(primary(p))
  # USING (PostgreSQL)
  if isKeyw(p, "using"):
    if p.dialect notin {pgsql, generic}:
      sqlError(p, "DELETE USING is only supported by the pgsql driver (got " &
        dialectName(p.dialect) & ")")
    getTok(p)
    var u = newNode(nkUsing)
    u.add(parseFromItem(p))
    while p.tok.kind == tkComma:
      getTok(p)
      u.add(parseFromItem(p))
    result.add(u)
  if isKeyw(p, "where"):
    result.add(parseWhere(p))
  else:
    # keep legacy nkNone if no extras
    if not (isKeyw(p, "order") or isKeyw(p, "limit") or isKeyw(p, "returning")):
      result.add(newNode(nkNone))
  if isKeyw(p, "order"):
    if p.dialect == pgsql:
      sqlError(p, "DELETE ORDER BY is not supported by the pgsql driver")
    getTok(p)
    eat(p, "by")
    var orderNode = newNode(nkOrder)
    while true:
      orderNode.add(parseExpr(p))
      if p.tok.kind != tkComma: break
      getTok(p)
    result.add(orderNode)
  if isKeyw(p, "limit"):
    if p.dialect == pgsql:
      sqlError(p, "DELETE LIMIT is not supported by the pgsql driver")
    getTok(p)
    var lim = newNode(nkLimit)
    if p.tok.kind == tkInteger:
      lim.add(newNode(nkIntegerLit, p.tok.literal))
      getTok(p)
    result.add(lim)
  if isKeyw(p, "returning"):
    if not dialectAllows(p.dialect, featReturning):
      sqlError(p, "RETURNING is not supported by the " &
        dialectName(p.dialect) & " driver")
    getTok(p)
    var ret = newNode(nkReturning)
    if isOpr(p, "*"):
      ret.add(newNode(nkIdent, "*"))
      getTok(p)
    else:
      while true:
        ret.add(parseExpr(p))
        if p.tok.kind == tkComma:
          getTok(p)
          continue
        break
    result.add(ret)

proc parseWith(p: var SqlParser, topLevel = true): SqlNode =
  getTok(p) # consume WITH
  result = newNode(nkWith)
  if isKeyw(p, "recursive"):
    result.add(newNode(nkIdent, "recursive"))
    getTok(p)
  while true:
    if p.tok.kind notin {tkIdentifier, tkQuotedIdentifier}:
      sqlError(p, "identifier expected")
    var cte = newNode(nkCte)
    cte.add(newNode(nkIdent, p.tok.literal))
    getTok(p)
    if p.tok.kind == tkParLe:
      cte.add(parseParenExprList(p))
    if not isKeyw(p, "as"):
      sqlError(p, "AS expected")
    getTok(p)
    if p.tok.kind != tkParLe:
      sqlError(p, "'(' expected")
    getTok(p)
    var body: SqlNode
    if isKeyw(p, "with"):
      body = parseWith(p, false)
    elif isKeyw(p, "select"):
      body = parseSelect(p, false)
    else:
      sqlError(p, "SELECT expected")
    cte.add(body)
    if p.tok.kind != tkParRi:
      sqlError(p, "')' expected")
    getTok(p)
    result.add(cte)
    if p.tok.kind == tkComma:
      getTok(p)
      continue
    break
  if isKeyw(p, "select"):
    result.add(parseSelect(p, false))
  elif isKeyw(p, "insert"):
    result.add(parseInsert(p))
  elif isKeyw(p, "update"):
    result.add(parseUpdate(p))
  elif isKeyw(p, "delete"):
    result.add(parseDelete(p))
  else:
    sqlError(p, "SELECT/INSERT/UPDATE/DELETE expected")

proc parseSelect(p: var SqlParser, topLevel = true): SqlNode =
  if isKeyw(p, "with"):
    return parseWith(p, topLevel)
  getTok(p) # consume SELECT
  if isKeyw(p, "distinct"):
    getTok(p)
    result = newNode(nkSelectDistinct)
    if isKeyw(p, "on"):
      if not dialectAllows(p.dialect, featDistinctOn):
        sqlError(p, "DISTINCT ON is only supported by the pgsql driver (got " &
          dialectName(p.dialect) & ")")
      getTok(p)
      var d = newNode(nkDistinctOn)
      d.add(parseParenExprList(p))
      result.add(d)
  else:
    if isKeyw(p, "all"): getTok(p)
    result = newNode(nkSelect)
  var a = newNode(nkSelectColumns)
  while true:
    if isOpr(p, "*"):
      a.add(newNode(nkIdent, "*"))
      getTok(p)
    else:
      var pair = newNode(nkSelectPair)
      pair.add(parseExpr(p))
      a.add(pair)
      if isKeyw(p, "as"):
        getTok(p)
        pair.add(parseExpr(p))
      elif p.tok.kind == tkIdentifier and not isReserved(p.tok.literal):
        # implicit alias without AS
        pair.add(parseExpr(p))
      elif p.tok.kind == tkQuotedIdentifier:
        pair.add(parseExpr(p))
    if p.tok.kind != tkComma: break
    getTok(p)
  result.add(a)
  if isKeyw(p, "from"):
    var f = newNode(nkFrom)
    getTok(p)
    var firstIt = parseFromItem(p)
    # flatten parenthesized FROM like reference? keep as-is for compat:
    # if first is PrGroup(From), expand (handles FROM ((a,b))? rare)
    if firstIt.kind == nkPrGroup and firstIt.len == 1 and
        firstIt[0].kind == nkFrom:
      for inner in firstIt[0].sons:
        f.add(inner)
    else:
      f.add(firstIt)
    while true:
      if p.tok.kind == tkComma:
        getTok(p)
        var it = parseFromItem(p)
        if it.kind == nkPrGroup and it.len == 1 and it[0].kind == nkFrom:
          for inner in it[0].sons:
            f.add(inner)
        else:
          f.add(it)
        continue
      elif isKeyw(p, "join") or isKeyw(p, "inner") or isKeyw(p, "left") or
          isKeyw(p, "right") or isKeyw(p, "full") or isKeyw(p, "cross") or
          isKeyw(p, "natural") or isKeyw(p, "outer"):
        var joinKind = ""
        var jbuf = ""
        while p.tok.kind == tkIdentifier and jbuf.len < 80:
          if jbuf.len > 0: jbuf.add(' ')
          jbuf.add(p.tok.literal.toLowerAscii)
          if cmpIgnoreCase(p.tok.literal, "join") == 0:
            getTok(p)
            break
          getTok(p)
        joinKind = jbuf
        if joinKind.split(' ')[^1] != "join":
          if not isKeyw(p, "join"):
            sqlError(p, "JOIN expected")
          else:
            getTok(p)
        # validate OUTER alone etc. via parseJoinType rules:
        # bare OUTER or CROSS/NATURAL handling:
        let lowk = joinKind.toLowerAscii
        if lowk == "outer join" or lowk == "outer":
          sqlError(p, "join type expected")
        var joinNode = newNode(nkJoin)
        joinNode.add(newNode(nkIdent, joinKind))
        joinNode.add(parseFromItem(p))
        if lowk.contains("cross") or lowk.contains("natural"):
          if isKeyw(p, "on") or isKeyw(p, "using"):
            sqlError(p, "ON/USING not allowed for CROSS/NATURAL JOIN")
        else:
          if isKeyw(p, "on"):
            getTok(p)
            joinNode.add(parseExpr(p))
          elif isKeyw(p, "using"):
            getTok(p)
            var n = newNode(nkUsing)
            parseParIdentList(p, n)
            joinNode.add(n)
          else:
            # reference requires ON/USING for non-cross/natural; keep strict
            # except to preserve old tests? old tests always have ON/USING.
            sqlError(p, "ON or USING expected")
        f.add(joinNode)
        continue
      else:
        break
    result.add(f)
    # JOINs that were parsed inside parseFromItem (e.g. a JOIN b) are already
    # nested; the above loop handles comma-joins + explicit joins after first.
    # Note: parseFromItem itself handles joins, so FROM a JOIN b is parsed
    # either here or there; both paths produce equivalent AST (join node inside FROM).
    # To avoid double-parsing, the above is sufficient when parseFromItem returns
    # only leaf items. Since our parseFromItem also handles joins, the above
    # join branch handles cases where parseFromItem returned leaf (no join).
    # This matches legacy behaviour where JOIN is part of FROM.
  if isKeyw(p, "where"):
    result.add(parseWhere(p))
  if isKeyw(p, "group"):
    getTok(p)
    eat(p, "by")
    var g = newNode(nkGroup)
    while true:
      g.add(parseExpr(p))
      if p.tok.kind != tkComma: break
      getTok(p)
    result.add(g)
  if isKeyw(p, "having"):
    getTok(p)
    var h = newNode(nkHaving)
    h.add(parseExpr(p))
    # HAVING may have comma list? keep single + commas
    while p.tok.kind == tkComma:
      getTok(p)
      h.add(parseExpr(p))
    result.add(h)
  if isKeyw(p, "order"):
    getTok(p)
    eat(p, "by")
    var n = newNode(nkOrder)
    while true:
      var e = parseExpr(p)
      if isKeyw(p, "asc"):
        getTok(p)
      elif isKeyw(p, "desc"):
        getTok(p)
        var x = newNode(nkDesc)
        x.add(e)
        e = x
      n.add(e)
      if p.tok.kind != tkComma: break
      getTok(p)
    result.add(n)
  if isKeyw(p, "limit"):
    getTok(p)
    var l = newNode(nkLimit)
    if p.tok.kind == tkInteger:
      l.add(newNode(nkIntegerLit, p.tok.literal))
      getTok(p)
      if p.tok.kind == tkComma:
        if not dialectAllows(p.dialect, featLimitComma):
          sqlError(p, "LIMIT offset, count is not supported by the " &
            dialectName(p.dialect) & " driver; use LIMIT count OFFSET offset instead")
        getTok(p)
        if p.tok.kind == tkInteger:
          l.add(newNode(nkIntegerLit, p.tok.literal))
          getTok(p)
        elif p.tok.kind == tkPlaceholder:
          validatePlaceholder(p, p.tok.literal)
          l.add(newNode(nkPlaceholder, p.tok.literal))
          getTok(p)
        else:
          sqlError(p, "numeric limit expected")
      elif isKeyw(p, "offset"):
        getTok(p)
        if p.tok.kind == tkInteger:
          var offNode = newNode(nkOffset)
          offNode.add(newNode(nkIntegerLit, p.tok.literal))
          getTok(p)
          result.add(offNode)
        elif p.tok.kind == tkPlaceholder:
          validatePlaceholder(p, p.tok.literal)
          var offNode = newNode(nkOffset)
          offNode.add(newNode(nkPlaceholder, p.tok.literal))
          getTok(p)
          result.add(offNode)
    elif p.tok.kind == tkPlaceholder:
      validatePlaceholder(p, p.tok.literal)
      l.add(newNode(nkPlaceholder, p.tok.literal))
      getTok(p)
      if p.tok.kind == tkComma:
        if not dialectAllows(p.dialect, featLimitComma):
          sqlError(p, "LIMIT offset, count is not supported by the " &
            dialectName(p.dialect) & " driver")
        getTok(p)
        if p.tok.kind == tkInteger:
          l.add(newNode(nkIntegerLit, p.tok.literal))
          getTok(p)
        elif p.tok.kind == tkPlaceholder:
          validatePlaceholder(p, p.tok.literal)
          l.add(newNode(nkPlaceholder, p.tok.literal))
          getTok(p)
    elif isKeyw(p, "all"):
      l.add(newNode(nkIdent, "all"))
      getTok(p)
    else:
      # allow expr (e.g. placeholder already handled, or numeric via parseExpr?)
      l.add(parseExpr(p))
    result.add(l)
  elif isKeyw(p, "offset"):
    getTok(p)
    var o = newNode(nkOffset)
    if p.tok.kind == tkInteger:
      o.add(newNode(nkIntegerLit, p.tok.literal))
      getTok(p)
    elif p.tok.kind == tkPlaceholder:
      validatePlaceholder(p, p.tok.literal)
      o.add(newNode(nkPlaceholder, p.tok.literal))
      getTok(p)
    else:
      o.add(parseExpr(p))
    if isKeyw(p, "row") or isKeyw(p, "rows"):
      getTok(p)
    result.add(o)
  if isKeyw(p, "fetch"):
    if not dialectAllows(p.dialect, featFetchFirst):
      sqlError(p, "FETCH FIRST is only supported by the pgsql driver (got " &
        dialectName(p.dialect) & ")")
    getTok(p)
    if not isKeyw(p, "first"):
      sqlError(p, "FIRST expected")
    getTok(p)
    var fnode = newNode(nkFetch)
    if p.tok.kind == tkInteger:
      fnode.add(newNode(nkIntegerLit, p.tok.literal))
      getTok(p)
    if isKeyw(p, "rows") or isKeyw(p, "row"):
      getTok(p)
      if isKeyw(p, "only"):
        fnode.add(newNode(nkIdent, "only"))
        getTok(p)
    result.add(fnode)
  if isKeyw(p, "returning"):
    if not dialectAllows(p.dialect, featReturning):
      sqlError(p, "RETURNING is not supported by the " &
        dialectName(p.dialect) & " driver")
    getTok(p)
    var ret = newNode(nkReturning)
    if isOpr(p, "*"):
      ret.add(newNode(nkIdent, "*"))
      getTok(p)
    else:
      while true:
        ret.add(parseExpr(p))
        if p.tok.kind == tkComma:
          getTok(p)
          continue
        break
    result.add(ret)
  # UNION / INTERSECT / EXCEPT chaining
  while isKeyw(p, "union") or isKeyw(p, "intersect") or isKeyw(p, "except"):
    let setOp = p.tok.literal.toLowerAscii
    getTok(p)
    var setNode =
      if setOp == "union": newNode(nkUnion)
      elif setOp == "intersect": newNode(nkIntersect)
      else: newNode(nkExcept)
    if isKeyw(p, "all") or isKeyw(p, "distinct"):
      setNode.add(newNode(nkIdent, p.tok.literal.toLowerAscii))
      getTok(p)
    setNode.add(result)
    if isKeyw(p, "select"):
      setNode.add(parseSelect(p, false))
    elif isKeyw(p, "with"):
      setNode.add(parseWith(p, false))
    else:
      sqlError(p, "SELECT expected")
    result = setNode

proc parseCreate(p: var SqlParser): SqlNode =
  getTok(p) # consume CREATE
  optKeyw(p, "cached")
  optKeyw(p, "memory")
  optKeyw(p, "temp")
  optKeyw(p, "global")
  optKeyw(p, "local")
  optKeyw(p, "temporary")
  var isUniqueIdx = false
  if isKeyw(p, "unique"):
    # Could be CREATE UNIQUE INDEX or CREATE UNIQUE ... table? Only INDEX uses UNIQUE.
    # Peek: if next is INDEX, treat as unique index marker, else keep as opt (ignore)
    let nxt = peekTok(p)
    if nxt.kind == tkIdentifier and cmpIgnoreCase(nxt.literal, "index") == 0:
      isUniqueIdx = true
      getTok(p)
  optKeyw(p, "hash")
  if isKeyw(p, "table"):
    result = parseTableDef(p)
  elif isKeyw(p, "type"):
    result = parseTypeDef(p)
  elif isKeyw(p, "index"):
    result = parseIndexDef(p)
    if isUniqueIdx:
      # prepend UNIQUE marker: parseIndexDef already handles UNIQUE prefix when
      # UNIQUE not pre-consumed, but here it was. Insert marker.
      # result sons: [indexName/table/...]; insert UNIQUE at front if missing
      if result.len == 0 or result[0].kind != nkUnique:
        var newSons = @[newNode(nkUnique)] & result.sons
        result.sons = newSons
  elif isKeyw(p, "unique"):
    # CREATE UNIQUE INDEX where UNIQUE not pre-consumed above (e.g. after TEMP)
    getTok(p)
    isUniqueIdx = true
    if isKeyw(p, "index"):
      result = parseIndexDef(p)
      if result.len == 0 or result[0].kind != nkUnique:
        var newSons = @[newNode(nkUnique)] & result.sons
        result.sons = newSons
    else:
      sqlError(p, "INDEX expected")
  elif isKeyw(p, "view"):
    getTok(p)
    var ifNot = false
    if isKeyw(p, "if"):
      getTok(p); eat(p, "not"); eat(p, "exists")
      ifNot = true
    result = if ifNot: newNode(nkCreateViewIfNotExists) else: newNode(nkCreateView)
    if isKeyw(p, "temp") or isKeyw(p, "temporary"):
      result.add(newNode(nkIdent, "temp"))
      getTok(p)
    result.add(readName(p))
    if p.tok.kind == tkParLe:
      result.add(parseParenExprList(p))
    eat(p, "as")
    if isKeyw(p, "select") or isKeyw(p, "with"):
      if isKeyw(p, "with"):
        result.add(parseWith(p, false))
      else:
        result.add(parseSelect(p, false))
    else:
      sqlError(p, "SELECT expected")
  elif isKeyw(p, "schema") or isKeyw(p, "database"):
    let isSchema = isKeyw(p, "schema")
    getTok(p)
    var ifNot = false
    if isKeyw(p, "if"):
      getTok(p); eat(p, "not"); eat(p, "exists")
      ifNot = true
    result = if ifNot: newNode(nkCreateSchemaIfNotExists) else: newNode(nkCreateSchema)
    result.add(newNode(nkIdent, if isSchema: "schema" else: "database"))
    result.add(readName(p))
  else:
    sqlError(p, "TABLE/TYPE/INDEX/VIEW/SCHEMA expected")

proc parseDrop(p: var SqlParser): SqlNode =
  getTok(p) # consume DROP
  if not (isKeyw(p, "table") or isKeyw(p, "type") or isKeyw(p, "index") or
      isKeyw(p, "view")):
    sqlError(p, "TABLE/TYPE/INDEX/VIEW expected")
  let kindTok = p.tok.literal.toLowerAscii
  getTok(p)
  var ifExists = false
  if isKeyw(p, "if"):
    getTok(p)
    eat(p, "exists")
    ifExists = true
  case kindTok
  of "table": result = if ifExists: newNode(nkDropTableIfExists) else: newNode(nkDropTable)
  of "type": result = if ifExists: newNode(nkDropTypeIfExists) else: newNode(nkDropType)
  of "index": result = if ifExists: newNode(nkDropIndexIfExists) else: newNode(nkDropIndex)
  of "view": result = if ifExists: newNode(nkDropViewIfExists) else: newNode(nkDropView)
  else: result = newNode(nkDrop)
  while true:
    result.add(readName(p))
    if isKeyw(p, "cascade") or isKeyw(p, "restrict"):
      if p.dialect == sqlite:
        sqlError(p, "SQLite does not support CASCADE/RESTRICT with DROP")
      result.add(newNode(nkIdent, p.tok.literal.toLowerAscii))
      getTok(p)
    if p.tok.kind == tkComma:
      getTok(p)
      continue
    break

proc parseAlterTable(p: var SqlParser): SqlNode =
  getTok(p) # consume ALTER
  if not isKeyw(p, "table"):
    sqlError(p, "TABLE expected")
  getTok(p)
  result = newNode(nkAlterTable)
  result.add(readName(p))
  while true:
    if isKeyw(p, "add"):
      getTok(p)
      if isKeyw(p, "constraint"):
        var addC = newNode(nkAlterAddConstraint)
        addC.add(parseConstraint(p))
        result.add(addC)
      elif isKeyw(p, "primary") or isKeyw(p, "unique") or isKeyw(p, "foreign") or
          isKeyw(p, "check"):
        var cnode = newNode(nkConstraint)
        if isKeyw(p, "primary"):
          getTok(p); eat(p, "key")
          var pk = newNode(nkPrimaryKey)
          if p.tok.kind == tkParLe: pk.add(parseParenExprList(p))
          cnode.add(pk)
        elif isKeyw(p, "unique"):
          getTok(p)
          var uq = newNode(nkUnique)
          if p.tok.kind == tkParLe: uq.add(parseParenExprList(p))
          cnode.add(uq)
        elif isKeyw(p, "foreign"):
          getTok(p); eat(p, "key")
          var fk = newNode(nkForeignKey)
          if p.tok.kind == tkParLe: fk.add(parseParenExprList(p))
          eat(p, "references")
          fk.add(readName(p))
          if p.tok.kind == tkParLe: fk.add(parseParenExprList(p))
          cnode.add(fk)
        elif isKeyw(p, "check"):
          var chk = parseCheck(p)
          cnode.add(chk)
        var addC = newNode(nkAlterAddConstraint)
        addC.add(cnode)
        result.add(addC)
      else:
        if isKeyw(p, "column"): getTok(p)
        var colDef = newNode(nkColumnDef)
        if p.tok.kind in {tkIdentifier, tkQuotedIdentifier}:
          colDef.add(newNode(nkIdent, p.tok.literal))
          getTok(p)
        else: sqlError(p, "identifier expected")
        if p.tok.kind in {tkIdentifier, tkQuotedIdentifier, tkParLe}:
          colDef.add(parseDataType(p))
        parseColumnConstraints(p, colDef)
        var addNode = newNode(nkAlterAddColumn)
        addNode.add(colDef)
        result.add(addNode)
    elif isKeyw(p, "modify") or isKeyw(p, "change"):
      if p.dialect notin {mysql, generic}:
        sqlError(p, "MODIFY/CHANGE COLUMN is only supported by the mysql driver (got " &
          dialectName(p.dialect) & ")")
      let isChange = isKeyw(p, "change")
      getTok(p)
      if isKeyw(p, "column"): getTok(p)
      var colDef = newNode(nkColumnDef)
      if p.tok.kind in {tkIdentifier, tkQuotedIdentifier}:
        colDef.add(newNode(nkIdent, p.tok.literal))
        getTok(p)
      else: sqlError(p, "identifier expected")
      if isChange:
        if p.tok.kind in {tkIdentifier, tkQuotedIdentifier}:
          var newDef = newNode(nkColumnDef)
          newDef.add(newNode(nkIdent, p.tok.literal))
          getTok(p)
          if p.tok.kind in {tkIdentifier, tkQuotedIdentifier, tkParLe}:
            newDef.add(parseDataType(p))
          parseColumnConstraints(p, newDef)
          var alt = newNode(nkAlterAlterColumn)
          alt.add(colDef[0])
          alt.add(newDef)
          result.add(alt)
          if p.tok.kind == tkComma:
            getTok(p)
            continue
          break
        else: sqlError(p, "identifier expected")
      if p.tok.kind in {tkIdentifier, tkQuotedIdentifier, tkParLe}:
        colDef.add(parseDataType(p))
      parseColumnConstraints(p, colDef)
      var altM = newNode(nkAlterAlterColumn)
      altM.add(colDef[0])
      if colDef.len > 1: altM.add(colDef[1])
      for i in 2 ..< colDef.len: altM.add(colDef[i])
      result.add(altM)
    elif isKeyw(p, "drop"):
      getTok(p)
      if isKeyw(p, "column"): getTok(p)
      if p.tok.kind notin {tkIdentifier, tkQuotedIdentifier}:
        sqlError(p, "identifier expected")
      var nameNode = newNode(nkIdent, p.tok.literal)
      getTok(p)
      var dropNode = newNode(nkAlterDropColumn)
      dropNode.add(nameNode)
      if isKeyw(p, "cascade") or isKeyw(p, "restrict"):
        if p.dialect == sqlite:
          sqlError(p, "SQLite does not support CASCADE/RESTRICT with DROP")
        dropNode.add(newNode(nkIdent, p.tok.literal.toLowerAscii))
        getTok(p)
      result.add(dropNode)
    elif isKeyw(p, "alter"):
      getTok(p)
      eat(p, "column")
      if p.tok.kind notin {tkIdentifier, tkQuotedIdentifier}:
        sqlError(p, "identifier expected")
      var colName = newNode(nkIdent, p.tok.literal)
      getTok(p)
      if isKeyw(p, "set") and isNextKeyw(p, "default"):
        getTok(p); getTok(p)
        var setDef = newNode(nkAlterSetDefault)
        setDef.add(colName)
        setDef.add(parseExpr(p))
        result.add(setDef)
      elif isKeyw(p, "drop") and isNextKeyw(p, "default"):
        getTok(p); getTok(p)
        var dropDef = newNode(nkAlterDropDefault)
        dropDef.add(colName)
        result.add(dropDef)
      elif isKeyw(p, "type"):
        getTok(p)
        var typeNode = parseDataType(p)
        var alt = newNode(nkAlterAlterColumn)
        alt.add(colName)
        alt.add(typeNode)
        result.add(alt)
      elif isKeyw(p, "set") and isNextKeyw(p, "not"):
        getTok(p); getTok(p)
        eat(p, "null")
        var alt = newNode(nkAlterAlterColumn)
        alt.add(colName)
        alt.add(newNode(nkNotNull))
        result.add(alt)
      elif isKeyw(p, "drop") and isNextKeyw(p, "not"):
        getTok(p); getTok(p)
        eat(p, "null")
        var alt2 = newNode(nkAlterAlterColumn)
        alt2.add(colName)
        alt2.add(newNode(nkNull))
        result.add(alt2)
      else:
        sqlError(p, "SET/DROP/TYPE expected")
    elif isKeyw(p, "rename"):
      getTok(p)
      if isKeyw(p, "column"):
        getTok(p)
        if p.tok.kind notin {tkIdentifier, tkQuotedIdentifier}:
          sqlError(p, "identifier expected")
        var oldName = newNode(nkIdent, p.tok.literal)
        getTok(p)
        eat(p, "to")
        if p.tok.kind notin {tkIdentifier, tkQuotedIdentifier}:
          sqlError(p, "identifier expected")
        var newName = newNode(nkIdent, p.tok.literal)
        getTok(p)
        var rn = newNode(nkAlterRenameColumn)
        rn.add(oldName)
        rn.add(newName)
        result.add(rn)
      elif isKeyw(p, "to"):
        getTok(p)
        var newTbl = readName(p)
        var rt = newNode(nkAlterRenameTable)
        rt.add(newTbl)
        result.add(rt)
      else:
        sqlError(p, "COLUMN/TO expected")
    else:
      sqlError(p, "ADD/DROP/ALTER/RENAME expected")
    if p.tok.kind == tkComma:
      getTok(p)
      continue
    break

proc parsePragma(p: var SqlParser): SqlNode =
  getTok(p) # consume PRAGMA
  if not dialectAllows(p.dialect, featPragma):
    sqlError(p, "PRAGMA is only supported by the sqlite driver (got " &
      dialectName(p.dialect) & ")")
  result = newNode(nkPragma)
  if p.tok.kind in {tkIdentifier, tkQuotedIdentifier}:
    result.add(newNode(nkIdent, p.tok.literal))
    getTok(p)
  else:
    sqlError(p, "identifier expected")
  if p.tok.kind == tkOperator and p.tok.literal == "=":
    getTok(p)
    result.add(parseExpr(p))

proc parseVacuumAttach(p: var SqlParser): SqlNode =
  if isKeyw(p, "vacuum"):
    getTok(p)
    if not dialectAllows(p.dialect, featPragma):
      sqlError(p, "VACUUM is only supported by the sqlite driver (got " &
        dialectName(p.dialect) & ")")
    result = newNode(nkVacuum)
    if p.tok.kind in {tkIdentifier} and not isKeyw(p, "into"):
      result.add(newNode(nkIdent, p.tok.literal))
      getTok(p)
    if isKeyw(p, "into"):
      getTok(p)
      result.add(parseExpr(p))
  elif isKeyw(p, "attach"):
    getTok(p)
    if not dialectAllows(p.dialect, featPragma):
      sqlError(p, "ATTACH is only supported by the sqlite driver (got " &
        dialectName(p.dialect) & ")")
    result = newNode(nkAttach)
    result.add(parseExpr(p))
    eat(p, "as")
    result.add(parseExpr(p))
  else:
    sqlError(p, "VACUUM/ATTACH expected")

proc parseStmt(p: var SqlParser; parent: SqlNode) =
  if isKeyw(p, "create"):
    parent.add parseCreate(p)
  elif isKeyw(p, "insert"):
    parent.add parseInsert(p)
  elif isKeyw(p, "replace"):
    parent.add parseReplace(p)
  elif isKeyw(p, "update"):
    parent.add parseUpdate(p)
  elif isKeyw(p, "delete"):
    parent.add parseDelete(p)
  elif isKeyw(p, "select") or isKeyw(p, "with"):
    if isKeyw(p, "with"):
      parent.add parseWith(p)
    else:
      parent.add parseSelect(p)
  elif isKeyw(p, "alter"):
    parent.add parseAlterTable(p)
  elif isKeyw(p, "drop"):
    parent.add parseDrop(p)
  elif isKeyw(p, "pragma"):
    parent.add parsePragma(p)
  elif isKeyw(p, "vacuum") or isKeyw(p, "attach"):
    parent.add parseVacuumAttach(p)
  elif isKeyw(p, "begin"):
    getTok(p)
  else:
    sqlError(p, "SELECT, CREATE, UPDATE or DELETE expected")

proc parse(p: var SqlParser): SqlNode =
  ## parses the content of `p`'s input stream and returns the SQL AST.
  ## Syntax errors raise an `SqlParseError` exception.
  result = newNode(nkStmtList)
  while p.tok.kind != tkEof:
    parseStmt(p, result)
    if p.tok.kind == tkEof:
      break
    eat(p, tkSemicolon)

proc close(p: var SqlParser) =
  ## closes the parser `p`. The associated input stream is closed too.
  close(SqlLexer(p))

type
  SqlWriter = object
    indent: int
    upperCase: bool
    buffer: string

proc add(s: var SqlWriter, thing: char) =
  s.buffer.add(thing)

proc prepareAdd(s: var SqlWriter) {.inline.} =
  if s.buffer.len > 0 and s.buffer[^1] notin {' ', '\L', '(', '.'}:
    s.buffer.add(" ")

proc add(s: var SqlWriter, thing: string) =
  s.prepareAdd
  s.buffer.add(thing)

proc addKeyw(s: var SqlWriter, thing: string) =
  var keyw = thing
  if s.upperCase:
    keyw = keyw.toUpperAscii()
  s.add(keyw)

proc addIden(s: var SqlWriter, thing: string) =
  var iden = thing
  if iden.toLowerAscii() in reservedKeywords:
    iden = '"' & iden & '"'
  s.add(iden)

proc ra(n: SqlNode, s: var SqlWriter) {.gcsafe.}

proc rs(n: SqlNode, s: var SqlWriter, prefix = "(", suffix = ")", sep = ", ") =
  if n.len > 0:
    s.add(prefix)
    for i in 0 .. n.len-1:
      if i > 0: s.add(sep)
      ra(n.sons[i], s)
    s.add(suffix)

proc addMulti(s: var SqlWriter, n: SqlNode, sep = ',') =
  if n.len > 0:
    for i in 0 .. n.len-1:
      if i > 0: s.add(sep)
      ra(n.sons[i], s)

proc addMulti(s: var SqlWriter, n: SqlNode, sep = ',', prefix, suffix: char) =
  if n.len > 0:
    s.add(prefix)
    for i in 0 .. n.len-1:
      if i > 0: s.add(sep)
      ra(n.sons[i], s)
    s.add(suffix)

proc quoted(s: string): string =
  "\"" & replace(s, "\"", "\"\"") & "\""

func escape(result: var string; s: string) =
  result.add('\'')
  for c in items(s):
    case c
    of '\0'..'\31':
      result.add("\\x")
      result.add(toHex(ord(c), 2))
    of '\'': result.add("''")
    else: result.add(c)
  result.add('\'')

proc ra(n: SqlNode, s: var SqlWriter) =
  if n == nil: return
  case n.kind
  of nkNone: discard
  of nkIdent:
    if allCharsInSet(n.strVal, {'\33'..'\127'}):
      s.add(n.strVal)
    else:
      s.add(quoted(n.strVal))
  of nkQuotedIdent:
    s.add(quoted(n.strVal))
  of nkStringLit:
    s.prepareAdd
    s.buffer.escape(n.strVal)
  of nkBitStringLit:
    s.add("B'" & n.strVal & "'")
  of nkHexStringLit:
    s.add("X'" & n.strVal & "'")
  of nkIntegerLit, nkNumericLit:
    s.add(n.strVal)
  of nkPlaceholder, nkRaw:
    s.add(n.strVal)
  of nkPrimaryKey:
    s.addKeyw("primary key")
    rs(n, s)
  of nkForeignKey:
    s.addKeyw("foreign key")
    rs(n, s)
  of nkNotNull:
    s.addKeyw("not null")
  of nkNull:
    s.addKeyw("null")
  of nkDot:
    ra(n.sons[0], s)
    s.add('.')
    ra(n.sons[1], s)
  of nkDotDot:
    ra(n.sons[0], s)
    s.add(". .")
    ra(n.sons[1], s)
  of nkPrefix:
    ra(n.sons[0], s)
    s.add(' ')
    ra(n.sons[1], s)
  of nkInfix:
    ra(n.sons[1], s)
    s.add(' ')
    ra(n.sons[0], s)
    s.add(' ')
    ra(n.sons[2], s)
  of nkCall, nkColumnReference:
    ra(n.sons[0], s)
    s.add('(')
    for i in 1..n.len-1:
      if i > 1: s.add(',')
      ra(n.sons[i], s)
    s.add(')')
  of nkPrGroup:
    s.add('(')
    s.addMulti(n)
    s.add(')')
  of nkReferences:
    s.addKeyw("references")
    if n.len > 0: ra(n.sons[0], s)
    for i in 1 ..< n.len:
      ra(n.sons[i], s)
  of nkDefault:
    s.addKeyw("default")
    ra(n.sons[0], s)
  of nkCheck:
    s.addKeyw("check")
    ra(n.sons[0], s)
  of nkConstraint:
    if n.len > 0 and n[0].kind == nkIdent:
      s.addKeyw("constraint")
      ra(n.sons[0], s)
      for i in 1 ..< n.len:
        ra(n.sons[i], s)
    else:
      for ch in n.sons:
        ra(ch, s)
  of nkUnique:
    s.addKeyw("unique")
    rs(n, s)
  of nkIdentity:
    s.addKeyw("identity")
  of nkColumnDef:
    rs(n, s, "", "", " ")
  of nkStmtList:
    for i in 0..n.len-1:
      ra(n.sons[i], s)
      s.add(';')
  of nkInsert:
    s.addKeyw("insert")
    var idx = 0
    if n.len > 0 and n[0].kind == nkIdent and
        n[0].strVal.toLowerAscii.startsWith("or "):
      s.addKeyw(n[0].strVal)
      idx = 1
    s.addKeyw("into")
    if idx < n.len:
      ra(n[idx], s); inc idx
    if idx < n.len and n[idx].kind == nkColumnList:
      ra(n[idx], s); inc idx
    elif idx < n.len and n[idx].kind == nkNone:
      # legacy no-column marker: render nothing
      inc idx
    while idx < n.len:
      let c = n[idx]
      case c.kind
      of nkValueList:
        # single-row flat vs multi-row with ColumnList rows
        var isMulti = false
        for ch in c.sons:
          if ch.kind == nkColumnList:
            isMulti = true
            break
        if isMulti:
          s.addKeyw("values")
          for ri, row in c.sons:
            if ri > 0: s.add(',')
            # row is ColumnList
            rs(row, s)
        else:
          ra(c, s)
      of nkSelect, nkSelectDistinct, nkWith, nkUnion, nkIntersect, nkExcept:
        s.add(' ')
        ra(c, s)
      of nkDefault:
        s.addKeyw("default values")
      of nkIdent:
        # "default values" as ident (REPLACE path) or other
        s.add(' ')
        ra(c, s)
      of nkOnConflict, nkOnDuplicateKey, nkReturning:
        ra(c, s)
      else:
        s.add(' ')
        ra(c, s)
      inc idx
  of nkUpdate:
    s.addKeyw("update")
    if n.len == 0:
      discard
    else:
      ra(n.sons[0], s)
    var uidx = 1
    # alias detection: nkIdent right after table, before assignments
    if n.len > 2 and n[1].kind == nkIdent and n[2].kind == nkAsgn:
      s.addKeyw("as")
      ra(n[1], s)
      uidx = 2
    elif n.len > 2 and n[1].kind == nkQuotedIdent and n[2].kind == nkAsgn:
      s.addKeyw("as")
      ra(n[1], s)
      uidx = 2
    # assignments: either flat nkAsgn sequence (legacy) or single nkSelectColumns
    if uidx < n.len and n[uidx].kind == nkSelectColumns:
      # reference-style assignments (should not happen for legacy, but handle)
      s.addKeyw("set")
      ra(n[uidx], s)
      inc uidx
    else:
      var firstAsgn = true
      while uidx < n.len and n[uidx].kind == nkAsgn:
        if firstAsgn:
          s.addKeyw("set")
          firstAsgn = false
        else:
          s.add(", ")
        ra(n[uidx], s)
        inc uidx
      # if no assignments found but next is SelectColumns (new style with alias case)
      if firstAsgn and uidx < n.len and n[uidx].kind == nkSelectColumns:
        s.addKeyw("set")
        ra(n[uidx], s)
        inc uidx
    while uidx < n.len:
      ra(n[uidx], s)
      inc uidx
  of nkDelete:
    s.addKeyw("delete from")
    if n.len > 0: ra(n.sons[0], s)
    for i in 1 ..< n.len:
      let c = n.sons[i]
      if c.kind == nkUsing:
        # DELETE USING table list (no parens, comma-separated)
        s.addKeyw("using")
        for j, uitem in c.sons:
          if j > 0: s.add(',')
          ra(uitem, s)
      else:
        ra(c, s)
  of nkSelect, nkSelectDistinct:
    s.addKeyw("select")
    if n.kind == nkSelectDistinct:
      s.addKeyw("distinct")
    for i in 0 ..< n.len:
      ra(n.sons[i], s)
  of nkSelectColumns:
    for i, column in n.sons:
      if i > 0: s.add(',')
      ra(column, s)
  of nkSelectPair:
    ra(n.sons[0], s)
    if n.sons.len == 2:
      s.addKeyw("as")
      ra(n.sons[1], s)
  of nkFromItemPair:
    if n.len == 0:
      discard
    elif n.sons[0].kind in {nkIdent, nkQuotedIdent}:
      ra(n.sons[0], s)
    elif n.sons[0].kind == nkPrGroup:
      ra(n.sons[0], s)
    else:
      # subquery: Select, With, etc. wrapped in parens
      s.add('(')
      ra(n.sons[0], s)
      s.add(')')
    if n.sons.len == 2:
      s.addKeyw("as")
      ra(n.sons[1], s)
  of nkAsgn:
    ra(n.sons[0], s)
    s.add(" = ")
    ra(n.sons[1], s)
  of nkFrom:
    s.addKeyw("from")
    s.addMulti(n)
  of nkJoin, nkNaturalJoin:
    var joinType = n.sons[0].strVal
    if joinType == "":
      joinType = "join"
    else:
      joinType &= " " & "join"
    if n.kind == nkNaturalJoin:
      joinType = "natural " & joinType
    ra(n.sons[1], s)
    s.addKeyw(joinType)
    # If the right part of the join is not leaf, parenthesize it
    if n.sons[2].kind != nkFromItemPair:
      s.add('(')
      ra(n.sons[2], s)
      s.add(')')
    else:
      ra(n.sons[2], s)
    if n.sons.len > 3:
      if n.sons[3].kind != nkUsing:
        s.addKeyw("on")
      ra(n.sons[3], s)
  of nkUsing:
    s.addKeyw("using")
    rs(n, s)
  of nkGroup:
    s.addKeyw("group by")
    s.addMulti(n)
  of nkLimit:
    s.addKeyw("limit")
    s.addMulti(n)
  of nkOffset:
    s.addKeyw("offset")
    s.addMulti(n)
  of nkHaving:
    s.addKeyw("having")
    s.addMulti(n)
  of nkOrder:
    s.addKeyw("order by")
    s.addMulti(n)
  of nkDesc:
    ra(n.sons[0], s)
    s.addKeyw("desc")
  of nkUnion, nkIntersect, nkExcept:
    if n.len == 0:
      # legacy marker node (old parseSelect added empty Union)
      if n.kind == nkUnion: s.addKeyw("union")
      elif n.kind == nkIntersect: s.addKeyw("intersect")
      else: s.addKeyw("except")
    elif n.len == 1 and n[0].kind in {nkUnion, nkIntersect, nkExcept}:
      ra(n[0], s)
    else:
      # new shape: [marker?, left, right] or [left, right]
      var sidx = 0
      var marker = ""
      if n.len == 3 and n[0].kind == nkIdent:
        marker = n[0].strVal
        sidx = 1
      ra(n[sidx], s)
      if n.kind == nkUnion: s.addKeyw("union")
      elif n.kind == nkIntersect: s.addKeyw("intersect")
      else: s.addKeyw("except")
      if marker.len > 0:
        s.addKeyw(marker)
      ra(n[sidx+1], s)
  of nkColumnList:
    rs(n, s)
  of nkValueList:
    # flat single-row (legacy) vs multi-row with ColumnList rows
    var isMulti = false
    for ch in n.sons:
      if ch.kind == nkColumnList:
        isMulti = true
        break
    if isMulti:
      s.addKeyw("values")
      for ri, row in n.sons:
        if ri > 0: s.add(',')
        rs(row, s)
    else:
      s.addKeyw("values")
      rs(n, s)
  of nkWhere:
    s.addKeyw("where")
    ra(n.sons[0], s)
  of nkCreateTable, nkCreateTableIfNotExists:
    s.addKeyw("create table")
    if n.kind == nkCreateTableIfNotExists:
      s.addKeyw("if not exists")
    ra(n.sons[0], s)
    # split column defs vs trailing table options
    var ncols = n.len - 1
    # options are trailing nkIdent with specific values
    while ncols > 0:
      let lastIdx = ncols
      if lastIdx >= n.len: break
      let last = n[lastIdx]
      if last.kind == nkIdent and
          (cmpIgnoreCase(last.strVal, "without rowid") == 0 or
           cmpIgnoreCase(last.strVal, "strict") == 0 or
           last.strVal.toLowerAscii.startsWith("engine=")):
        dec ncols
      else:
        break
    s.add('(')
    for i in 1..ncols:
      if i > 1: s.add(',')
      ra(n.sons[i], s)
    s.add(");")
    for i in ncols+1 ..< n.len:
      s.add(' ')
      ra(n.sons[i], s)
  of nkCreateType, nkCreateTypeIfNotExists:
    s.addKeyw("create type")
    if n.kind == nkCreateTypeIfNotExists:
      s.addKeyw("if not exists")
    ra(n.sons[0], s)
    s.addKeyw("as")
    ra(n.sons[1], s)
  of nkCreateIndex, nkCreateIndexIfNotExists:
    s.addKeyw("create")
    var cidx = 0
    # optional UNIQUE marker (new style) – old style consumed UNIQUE before, so no marker
    if n.len > 0 and n[0].kind == nkUnique:
      s.addKeyw("unique")
      cidx = 1
    s.addKeyw("index")
    if n.kind == nkCreateIndexIfNotExists:
      s.addKeyw("if not exists")
    if cidx < n.len:
      # handle legacy PRIMARY KEY marker as first son?
      if n[cidx].kind == nkPrimaryKey:
        ra(n[cidx], s)
        inc cidx
      else:
        ra(n[cidx], s)
        inc cidx
    if cidx < n.len:
      # table name (or legacy second ident)
      # if remaining is single ColumnList + no table? old flat always has table
      if n[cidx].kind in {nkIdent, nkQuotedIdent}:
        s.addKeyw("on")
        ra(n[cidx], s)
        inc cidx
      elif n[cidx].kind == nkColumnList:
        # no table? shouldn't happen, but render
        discard
    # remaining: either flat idents (legacy) or ColumnList + Where (new)
    if cidx < n.len and n[cidx].kind == nkColumnList:
      # new style: ColumnList contains exprs, render as (cols)
      s.add('(')
      for i, col in n[cidx].sons:
        if i > 0: s.add(", ")
        ra(col, s)
      s.add(");")
      inc cidx
      # optional WHERE
      while cidx < n.len:
        ra(n[cidx], s)
        inc cidx
    else:
      s.add('(')
      var firstCol = true
      while cidx < n.len and n[cidx].kind in {nkIdent, nkQuotedIdent, nkIntegerLit, nkNumericLit}:
        if not firstCol: s.add(", ")
        firstCol = false
        ra(n[cidx], s)
        inc cidx
      s.add(");")
      while cidx < n.len:
        ra(n[cidx], s)
        inc cidx
  of nkEnumDef:
    s.addKeyw("enum")
    rs(n, s)
  of nkCase:
    s.addKeyw("case")
    for i in 0 ..< n.len:
      if n[i].kind in {nkWhen, nkElse}:
        s.add(' ')
      else:
        s.add(' ')
      ra(n[i], s)
    s.addKeyw("end")
  of nkWhen:
    s.addKeyw("when")
    ra(n[0], s)
    s.addKeyw("then")
    ra(n[1], s)
  of nkElse:
    s.addKeyw("else")
    ra(n[0], s)
  of nkCast:
    s.addKeyw("cast(")
    ra(n[0], s)
    s.addKeyw("as")
    ra(n[1], s)
    s.add(')')
  of nkWindow:
    ra(n[0], s)
    s.addKeyw("over")
    if n.len > 1:
      if n[1].kind == nkColumnList:
        s.add('(')
        for i, col in n[1].sons:
          if i > 0: s.add(',')
          ra(col, s)
        s.add(')')
      else:
        ra(n[1], s)
  of nkWith:
    s.addKeyw("with")
    var widx = 0
    if n.len > 0 and n[0].kind == nkIdent and cmpIgnoreCase(n[0].strVal, "recursive") == 0:
      s.addKeyw("recursive")
      widx = 1
    var first = true
    var bodyIdx = n.len
    for i in widx ..< n.len:
      if n[i].kind == nkCte:
        if not first: s.add(',')
        first = false
        ra(n[i], s)
      else:
        bodyIdx = i
        break
    if bodyIdx < n.len:
      s.add(' ')
      ra(n[bodyIdx], s)
  of nkCte:
    ra(n[0], s)
    var cidx = 1
    if n.len > 2:
      ra(n[1], s)
      cidx = 2
    s.addKeyw("as(")
    ra(n[cidx], s)
    s.add(')')
  of nkDistinctOn:
    s.addKeyw("on")
    ra(n[0], s)
  of nkFetch:
    s.addKeyw("fetch first")
    if n.len > 0: ra(n[0], s)
    s.addKeyw("rows only")
  of nkReturning:
    s.addKeyw("returning")
    for i, col in n.sons:
      if i > 0: s.add(',')
      ra(col, s)
  of nkOnConflict:
    s.addKeyw("on conflict")
    for c in n.sons:
      if c.kind == nkIdent and c.strVal == "do nothing":
        s.addKeyw("do nothing")
      elif c.kind == nkWhere:
        ra(c, s)
      elif c.kind == nkColumnList:
        ra(c, s)
      elif c.kind == nkSelectColumns:
        s.addKeyw("do update set")
        ra(c, s)
      else:
        s.add(' ')
        ra(c, s)
  of nkOnDuplicateKey:
    s.addKeyw("on duplicate key update")
    for i, a in n.sons:
      if i > 0: s.add(',')
      ra(a, s)
  of nkReplace:
    s.addKeyw("replace into")
    if n.len > 0: ra(n[0], s)
    for i in 1 ..< n.len:
      ra(n[i], s)
  of nkCreateView, nkCreateViewIfNotExists:
    s.addKeyw("create view")
    if n.kind == nkCreateViewIfNotExists:
      s.addKeyw("if not exists")
    var vidx = 0
    if n.len > 1 and n[0].kind == nkIdent and n[0].strVal == "temp":
      s.addKeyw("temp")
      vidx = 1
    if vidx < n.len: ra(n[vidx], s); inc vidx
    if vidx < n.len and n[vidx].kind == nkColumnList:
      ra(n[vidx], s); inc vidx
    if vidx < n.len:
      s.addKeyw("as")
      ra(n[vidx], s)
  of nkCreateSchema, nkCreateSchemaIfNotExists:
    s.addKeyw("create")
    if n.len > 0: ra(n[0], s)
    else: s.addKeyw("schema")
    if n.kind == nkCreateSchemaIfNotExists:
      s.addKeyw("if not exists")
    else:
      s.add(' ')
    if n.len > 1: ra(n[1], s)
  of nkPragma:
    s.addKeyw("pragma")
    if n.len > 0: ra(n[0], s)
    if n.len > 1:
      s.add(" = ")
      ra(n[1], s)
  of nkVacuum:
    s.addKeyw("vacuum")
    for c in n.sons:
      s.add(' ')
      ra(c, s)
  of nkAttach:
    s.addKeyw("attach")
    if n.len > 0: ra(n[0], s)
    if n.len > 1:
      s.addKeyw("as")
      ra(n[1], s)
  of nkDrop, nkDropIfExists, nkDropTable, nkDropTableIfExists, nkDropType,
      nkDropTypeIfExists, nkDropIndex, nkDropIndexIfExists, nkDropView,
      nkDropViewIfExists:
    var dkind = "drop"
    case n.kind
    of nkDropTable, nkDropTableIfExists: dkind = "drop table"
    of nkDropType, nkDropTypeIfExists: dkind = "drop type"
    of nkDropIndex, nkDropIndexIfExists: dkind = "drop index"
    of nkDropView, nkDropViewIfExists: dkind = "drop view"
    else: dkind = "drop"
    s.addKeyw(dkind)
    if n.kind in {nkDropIfExists, nkDropTableIfExists, nkDropTypeIfExists,
        nkDropIndexIfExists, nkDropViewIfExists}:
      s.addKeyw("if exists")
    for i, ch in n.sons:
      if i > 0 and ch.kind != nkIdent or i == 0:
        # cascade/restrict markers are nkIdent following a name; handle below
        discard
      if i > 0:
        let prevIsName = n[i-1].kind in {nkIdent, nkQuotedIdent}
        let curIsMode = ch.kind == nkIdent and
          (cmpIgnoreCase(ch.strVal, "cascade") == 0 or
           cmpIgnoreCase(ch.strVal, "restrict") == 0)
        if prevIsName and curIsMode:
          s.add(' ')
          ra(ch, s)
          continue
        # comma separation for names, space for modes already handled
        if not curIsMode:
          s.add(',')
        else:
          s.add(' ')
      ra(ch, s)
  of nkOnDelete:
    s.addKeyw("on delete")
    ra(n[0], s)
  of nkOnUpdate:
    s.addKeyw("on update")
    ra(n[0], s)
  of nkDeferrable:
    s.addKeyw("deferrable")
    for c in n.sons:
      s.add(' ')
      ra(c, s)
  of nkAlterTable:
    s.addKeyw("alter table")
    if n.len > 0: ra(n[0], s)
    for i in 1 ..< n.len:
      let c = n[i]
      if c.kind == nkAlterAddColumn or c.kind == nkAlterAddConstraint:
        s.addKeyw("add")
        ra(c[0], s)
      elif c.kind == nkAlterDropColumn:
        s.addKeyw("drop column")
        ra(c[0], s)
        if c.len > 1:
          s.add(' ')
          ra(c[1], s)
      elif c.kind == nkAlterAlterColumn:
        s.addKeyw("alter column")
        ra(c[0], s)
        if c.len > 1:
          s.add(' ')
          ra(c[1], s)
        for j in 2 ..< c.len:
          s.add(' ')
          ra(c[j], s)
      elif c.kind == nkAlterRenameColumn:
        s.addKeyw("rename column")
        ra(c[0], s)
        if c.len > 1:
          s.addKeyw("to")
          ra(c[1], s)
      elif c.kind == nkAlterRenameTable:
        s.addKeyw("rename to")
        ra(c[0], s)
      elif c.kind == nkAlterSetDefault:
        s.addKeyw("alter column")
        ra(c[0], s)
        s.addKeyw("set default")
        if c.len > 1: ra(c[1], s)
      elif c.kind == nkAlterDropDefault:
        s.addKeyw("alter column")
        ra(c[0], s)
        s.addKeyw("drop default")
  of nkAlterAddColumn, nkAlterDropColumn, nkAlterAlterColumn,
      nkAlterRenameColumn, nkAlterRenameTable, nkAlterAddConstraint,
      nkAlterSetDefault, nkAlterDropDefault:
    for ch in n.sons:
      ra(ch, s)

proc renderSql*(n: SqlNode, upperCase = false): string =
  ## Converts an SQL abstract syntax tree to its string representation.
  var s = SqlWriter(buffer: "", upperCase: upperCase)
  ra(n, s)
  return s.buffer

proc `$`*(n: SqlNode): string =
  ## an alias for `renderSql`.
  renderSql(n)

proc treeReprAux(s: SqlNode, level: int, result: var string) =
  result.add('\n')
  for i in 0 ..< level: result.add("  ")

  result.add($s.kind)
  if s.kind in LiteralNodes:
    result.add(' ')
    result.add(s.strVal)
  else:
    for son in s.sons:
      treeReprAux(son, level + 1, result)

proc treeRepr*(s: SqlNode): string =
  result = newStringOfCap(128)
  treeReprAux(s, 0, result)

import std/streams

proc open(L: var SqlLexer, input: Stream, filename: string) =
  lexbase.open(L, input)
  L.filename = filename

proc open(p: var SqlParser, input: Stream, filename: string,
    dialect: SqlDriver = generic) =
  ## opens the parser `p` and assigns the input stream `input` to it.
  ## `filename` is only used for error messages.
  open(SqlLexer(p), input, filename)
  p.dialect = dialect
  p.tok.kind = tkInvalid
  p.tok.literal = ""
  getTok(p)

proc parseSql*(input: Stream, filename: string, considerTypeParams = false,
    sqlDriver: SqlDriver = generic): SqlNode =
  ## parses the SQL from `input` into an AST and returns the AST.
  ## `filename` is only used for error messages.
  ## Syntax errors raise an `SqlParseError` exception.
  var p: SqlParser = SqlParser(considerTypeParams: considerTypeParams,
    dialect: sqlDriver)
  # ensure base lexer dialect is set before open overwrites? open sets it:
  open(p, input, filename, sqlDriver)
  try:
    result = parse(p)
  finally:
    close(p)

proc parseSql*(input: string, filename = "", considerTypeParams = false,
    sqlDriver: SqlDriver = generic): SqlNode =
  ## parses the SQL from `input` into an AST and returns the AST.
  ## `filename` is only used for error messages.
  ## Syntax errors raise an `SqlParseError` exception.
  parseSql(newStringStream(input), filename, considerTypeParams, sqlDriver)
