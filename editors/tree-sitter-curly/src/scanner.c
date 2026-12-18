// External scanner of the curly grammar.
//
// It reads what the rules of grammar.js cannot describe, and follows the
// lexer of the translator in each of them:
//
//  * A line break ends a statement if the line before can end there (the
//    grammar says so by asking for the token) and the next line does not
//    continue it.  A line continues the one before if it starts with an
//    operator, a comma, a semicolon, a closing bracket or one of `else`,
//    `where` and `deriving`.  A `-` or `!` directly in front of an operand,
//    the `@` of an attribute and the `$(` of a splice start a new statement.
//  * A `<` that touches the token before it opens type arguments, and inside
//    of them every `>` closes one list, also in `>>`.
//  * A `(` whose closing parenthesis is followed by `=>` starts the
//    parameters of a lambda.
//  * A `.` after white space and directly in front of a name is field access
//    on a continuation line.
//  * Strings end at `"` or `"""`, and `${` opens an expression inside of them.
//  * `[name|` opens a quasi-quote, whose text runs to `|]`.
//  * `yield` where a statement starts is the keyword if a blank and the
//    start of an expression follow it on its line; otherwise it is a name.
//  * A `?` that touches the operand in front of it takes the result of an
//    action, if no operator character follows it; `?.` in front of a field
//    name is that `?` and the dot of the field.
//  * `catch` in front of a `(` and `finally` in front of a `{` are the
//    clauses of a `try` on the line of the `}` in front of them; the grammar
//    asks for them only there.  At the start of a line they are names.
//  * `/* */` comments nest.

#include "tree_sitter/parser.h"

#include <stdbool.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

enum TokenType {
  AUTOMATIC_SEMICOLON,
  TIGHT_LT,
  CLOSE_ANGLE,
  LAMBDA_MARKER,
  LEADING_DOT,
  BLOCK_COMMENT,
  STRING_START,
  STRING_CONTENT,
  ESCAPE_SEQUENCE,
  INTERPOLATION_START,
  STRING_END,
  QUASI_QUOTE_START,
  QUASI_QUOTE_BODY,
  YIELD_KEYWORD,
  BIND_MARK,
  SHOW_INTERPOLATION_START,
  CATCH_KEYWORD,
  FINALLY_KEYWORD,
  ERROR_SENTINEL,
};

#define MAX_STRING_DEPTH 64
#define MAX_NESTING 200

typedef struct {
  // A block comment was returned in front of a line break that ends a
  // statement: the semicolon follows it, at this column.
  bool pending_semicolon;
  uint16_t pending_column;
  // The strings that are open around the current position, innermost last:
  // true for `"""`.
  uint8_t depth;
  bool triple[MAX_STRING_DEPTH];
} Scanner;

// ---------------------------------------------------------------------------
// Character classes

static bool is_space(int32_t c) {
  return c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f' || c == '\v' ||
         c == 0xA0 || c == 0xFEFF || c == 0x1680 || (c >= 0x2000 && c <= 0x200A) ||
         c == 0x2028 || c == 0x2029 || c == 0x202F || c == 0x205F || c == 0x3000;
}

// The same set as SYM in grammar.js.
static bool is_symbol(int32_t c) {
  switch (c) {
    case '!': case '#': case '$': case '%': case '&': case '*': case '+':
    case '.': case '/': case '<': case '=': case '>': case '?': case '@':
    case '\\': case '^': case '|': case '-': case '~': case ':':
      return true;
    default:
      return c == 0xD7 || c == 0xF7 || (c >= 0x2190 && c <= 0x22FF) ||
             (c >= 0x27F0 && c <= 0x27FF) || (c >= 0x2900 && c <= 0x2AFF);
  }
}

static bool is_digit(int32_t c) { return c >= '0' && c <= '9'; }

static bool is_upper(int32_t c) { return c >= 'A' && c <= 'Z'; }

// Letters outside ASCII are not told apart: all of them count as lower case.
static bool is_ident_start(int32_t c) {
  if (c < 0x80) return (c >= 'a' && c <= 'z') || is_upper(c) || c == '_';
  return !is_space(c) && !is_symbol(c);
}

static bool is_ident_char(int32_t c) {
  return is_ident_start(c) || is_digit(c) || c == '\'';
}

// Can this character start an operand?  It decides whether a `-`, `!` or `@`
// in front of it is a prefix.
static bool opens_operand(int32_t c) {
  return is_ident_start(c) || is_digit(c) || c == '"' || c == '\'' || c == '(' ||
         c == '[' || c == '{' || c == '`';
}

static void advance(TSLexer *lexer) { lexer->advance(lexer, false); }

static void skip(TSLexer *lexer) { lexer->advance(lexer, true); }

// ---------------------------------------------------------------------------
// Comments

// After `/*`: to the matching `*/`.  Says whether a line break was inside.
static bool finish_block_comment(TSLexer *lexer) {
  bool newline = false;
  unsigned depth = 1;
  while (depth > 0 && !lexer->eof(lexer)) {
    int32_t c = lexer->lookahead;
    advance(lexer);
    if (c == '\n') {
      newline = true;
    } else if (c == '*' && lexer->lookahead == '/') {
      advance(lexer);
      depth--;
    } else if (c == '/' && lexer->lookahead == '*') {
      advance(lexer);
      depth++;
    }
  }
  return newline;
}

static void finish_line(TSLexer *lexer) {
  while (!lexer->eof(lexer) && lexer->lookahead != '\n') advance(lexer);
}

// ---------------------------------------------------------------------------
// The token after a line break

// Reads the word at the current position, of which `size - 1` characters are
// kept.
static void read_word(TSLexer *lexer, char *word, unsigned size) {
  unsigned n = 0;
  while (is_ident_char(lexer->lookahead)) {
    if (n + 1 < size) {
      word[n++] = lexer->lookahead < 0x80 ? (char)lexer->lookahead : '?';
    } else {
      word[0] = '\0';
      n = size;
    }
    advance(lexer);
  }
  if (n < size) word[n] = '\0';
}

// Does the token at the current position continue the statement of the line
// before?  The position is on its first character.
static bool continues_statement(TSLexer *lexer) {
  int32_t c = lexer->lookahead;
  if (lexer->eof(lexer)) return true;
  if (c == ',' || c == ';' || c == ')' || c == ']' || c == '}') return true;
  if (is_symbol(c)) {
    unsigned length = 0;
    while (is_symbol(lexer->lookahead)) {
      advance(lexer);
      length++;
    }
    if (length == 1) {
      int32_t next = lexer->lookahead;
      if (c == '-' || c == '!' || c == '@') return !opens_operand(next);
      if (c == '$') return next != '(';
    }
    return true;
  }
  if (c == '`') {
    int32_t last = 0;
    advance(lexer);
    while (!lexer->eof(lexer) && lexer->lookahead != '`' && !is_space(lexer->lookahead)) {
      last = lexer->lookahead;
      advance(lexer);
    }
    return is_symbol(last);
  }
  if (is_ident_start(c)) {
    char word[10];
    read_word(lexer, word, sizeof word);
    return strcmp(word, "else") == 0 || strcmp(word, "where") == 0 ||
           strcmp(word, "deriving") == 0;
  }
  return false;
}

// Skips white space and comments up to the next token and says whether that
// token continues the statement.  `*newline` is set if a line break is passed.
static bool next_token_continues(TSLexer *lexer, bool *newline) {
  for (;;) {
    while (is_space(lexer->lookahead)) {
      if (lexer->lookahead == '\n') *newline = true;
      advance(lexer);
    }
    if (lexer->lookahead != '/') return continues_statement(lexer);
    advance(lexer);
    if (lexer->lookahead == '*') {
      advance(lexer);
      if (finish_block_comment(lexer)) *newline = true;
    } else if (lexer->lookahead == '/') {
      finish_line(lexer);
    } else {
      return true;  // an operator that starts with a slash
    }
  }
}

// ---------------------------------------------------------------------------
// Looking ahead over a bracket group

static bool skip_group(TSLexer *lexer, unsigned nesting);

// After the opening quote of a string: to its end.
static bool skip_string(TSLexer *lexer, unsigned nesting) {
  bool triple = false;
  if (lexer->lookahead == '"') {
    advance(lexer);
    if (lexer->lookahead != '"') return true;  // the empty string
    advance(lexer);
    triple = true;
  }
  for (;;) {
    if (lexer->eof(lexer)) return false;
    int32_t c = lexer->lookahead;
    advance(lexer);
    if (c == '\\') {
      if (!lexer->eof(lexer)) advance(lexer);
    } else if (c == '\n' && !triple) {
      return false;
    } else if ((c == '$' || c == '#') && lexer->lookahead == '{') {
      if (!skip_group(lexer, nesting + 1)) return false;
    } else if (c == '"') {
      if (!triple) return true;
      if (lexer->lookahead == '"') {
        advance(lexer);
        if (lexer->lookahead == '"') {
          advance(lexer);
          return true;
        }
      }
    }
  }
}

// The position is on an opening bracket: to the bracket that closes it.
// Strings, character literals, comments and quasi-quotes are passed as a
// whole.
static bool skip_group(TSLexer *lexer, unsigned nesting) {
  unsigned depth = 0;
  if (nesting > MAX_NESTING) return false;
  for (;;) {
    if (lexer->eof(lexer)) return false;
    int32_t c = lexer->lookahead;
    if (c == '(' || c == '{') {
      advance(lexer);
      depth++;
    } else if (c == '[') {
      advance(lexer);
      depth++;
      if (is_ident_start(lexer->lookahead)) {
        // `[name|` opens a quasi-quote, `[t|` a quotation
        char word[4];
        bool dotted = false;
        read_word(lexer, word, sizeof word);
        while (lexer->lookahead == '.' ) {
          advance(lexer);
          if (!is_ident_start(lexer->lookahead)) break;
          dotted = true;
          read_word(lexer, word, sizeof word);
        }
        bool quotation = !dotted && word[1] == '\0' &&
                         (word[0] == 'e' || word[0] == 'd' || word[0] == 't' || word[0] == 'p');
        if (lexer->lookahead == '|' && !quotation) {
          advance(lexer);
          for (;;) {
            if (lexer->eof(lexer)) return false;
            int32_t q = lexer->lookahead;
            advance(lexer);
            if (q == '|' && lexer->lookahead == ']') {
              advance(lexer);
              break;
            }
          }
          depth--;
        }
      }
    } else if (c == ')' || c == ']' || c == '}') {
      advance(lexer);
      if (depth == 0) return false;
      depth--;
    } else if (c == '"') {
      advance(lexer);
      if (!skip_string(lexer, nesting)) return false;
    } else if (c == '\'') {
      // a character literal, or the tick of a name quote or a promoted type
      advance(lexer);
      if (lexer->lookahead == '\\') {
        advance(lexer);
        if (!lexer->eof(lexer)) advance(lexer);
        while (is_ident_char(lexer->lookahead) && lexer->lookahead != '\'') advance(lexer);
        if (lexer->lookahead == '\'') advance(lexer);
      } else if (lexer->lookahead == '(' || lexer->lookahead == '[') {
        advance(lexer);
        if (lexer->lookahead == '\'') advance(lexer); else depth++;
      } else if (lexer->lookahead != '\'' && lexer->lookahead != '\n' && !lexer->eof(lexer)) {
        advance(lexer);
        if (lexer->lookahead == '\'') advance(lexer);
      }
    } else if (is_ident_char(c)) {
      while (is_ident_char(lexer->lookahead)) advance(lexer);
    } else if (c == '/') {
      advance(lexer);
      if (lexer->lookahead == '*') {
        advance(lexer);
        finish_block_comment(lexer);
      } else if (lexer->lookahead == '/') {
        finish_line(lexer);
      } else {
        while (is_symbol(lexer->lookahead)) advance(lexer);
      }
    } else if (is_symbol(c)) {
      while (is_symbol(lexer->lookahead)) advance(lexer);
    } else {
      advance(lexer);
    }
    if (depth == 0) return true;
  }
}

// The position is on a `(`.  Is its closing parenthesis followed by `=>`?
static bool starts_lambda(TSLexer *lexer) {
  if (!skip_group(lexer, 0)) return false;
  for (;;) {
    while (is_space(lexer->lookahead)) advance(lexer);
    if (lexer->lookahead != '/') break;
    advance(lexer);
    if (lexer->lookahead == '*') {
      advance(lexer);
      finish_block_comment(lexer);
    } else if (lexer->lookahead == '/') {
      finish_line(lexer);
    } else {
      return false;
    }
  }
  if (lexer->lookahead != '=') return false;
  advance(lexer);
  if (lexer->lookahead != '>') return false;
  advance(lexer);
  return !is_symbol(lexer->lookahead);
}

// ---------------------------------------------------------------------------
// Strings and quasi-quotes

static void scan_escape(TSLexer *lexer) {
  advance(lexer);  // the backslash
  int32_t c = lexer->lookahead;
  if (lexer->eof(lexer)) return;
  if (is_space(c)) {
    // a gap: backslash, white space, backslash
    while (is_space(lexer->lookahead)) advance(lexer);
    if (lexer->lookahead == '\\') advance(lexer);
    return;
  }
  advance(lexer);
  if (c == '^') {
    if (!lexer->eof(lexer) && lexer->lookahead != '"' && lexer->lookahead != '\n') advance(lexer);
  } else if (is_digit(c)) {
    while (is_digit(lexer->lookahead)) advance(lexer);
  } else if (c == 'x' || c == 'o') {
    while (is_digit(lexer->lookahead) || (lexer->lookahead >= 'a' && lexer->lookahead <= 'f') ||
           (lexer->lookahead >= 'A' && lexer->lookahead <= 'F')) {
      advance(lexer);
    }
  } else if (is_upper(c)) {
    // the names of the control characters: NUL, SOH, DC1, ...
    unsigned n = 1;
    while (n < 3 && (is_upper(lexer->lookahead) || is_digit(lexer->lookahead))) {
      advance(lexer);
      n++;
    }
  }
}

static bool scan_inside_string(Scanner *scanner, TSLexer *lexer) {
  bool triple = scanner->triple[scanner->depth - 1];
  bool content = false;
  for (;;) {
    if (lexer->eof(lexer)) break;
    int32_t c = lexer->lookahead;
    if (c == '"') {
      lexer->mark_end(lexer);
      advance(lexer);
      if (triple) {
        if (lexer->lookahead != '"') { content = true; continue; }
        advance(lexer);
        if (lexer->lookahead != '"') { content = true; continue; }
        advance(lexer);
      }
      if (content) {
        lexer->result_symbol = STRING_CONTENT;
        return true;
      }
      lexer->mark_end(lexer);
      scanner->depth--;
      lexer->result_symbol = STRING_END;
      return true;
    }
    // `${` and `#{` open an expression
    if (c == '$' || c == '#') {
      lexer->mark_end(lexer);
      advance(lexer);
      if (lexer->lookahead != '{') { content = true; continue; }
      if (content) {
        lexer->result_symbol = STRING_CONTENT;
        return true;
      }
      advance(lexer);
      lexer->mark_end(lexer);
      lexer->result_symbol = c == '$' ? INTERPOLATION_START : SHOW_INTERPOLATION_START;
      return true;
    }
    if (c == '\\') {
      if (!content) {
        scan_escape(lexer);
        lexer->result_symbol = ESCAPE_SEQUENCE;
      } else {
        lexer->result_symbol = STRING_CONTENT;
      }
      lexer->mark_end(lexer);
      return true;
    }
    if (c == '\n' && !triple) break;
    advance(lexer);
    content = true;
  }
  // The end of the line or of the file inside a string.  A string between
  // single quotes ends with its line, as it does for the translator, which
  // reports the missing quote.
  lexer->mark_end(lexer);
  if (content) {
    lexer->result_symbol = STRING_CONTENT;
    return true;
  }
  if (triple) return false;
  scanner->depth--;
  lexer->result_symbol = STRING_END;
  return true;
}

// The position is on a `"`.
static bool scan_string_start(Scanner *scanner, TSLexer *lexer) {
  bool triple = false;
  advance(lexer);
  lexer->mark_end(lexer);
  if (lexer->lookahead == '"') {
    advance(lexer);
    if (lexer->lookahead == '"') {
      advance(lexer);
      lexer->mark_end(lexer);
      triple = true;
    }
  }
  if (scanner->depth < MAX_STRING_DEPTH) scanner->triple[scanner->depth++] = triple;
  lexer->result_symbol = STRING_START;
  return true;
}

static const char *const HASKELL_KEYWORDS[] = {
  "case", "class", "data", "default", "deriving", "do", "else", "foreign", "if", "import",
  "in", "infix", "infixl", "infixr", "instance", "let", "module", "newtype", "of", "then",
  "type", "where", NULL,
};

// The position is on a `[`: `[name|` or `[Module.name|`.
static bool scan_quasi_quote_start(TSLexer *lexer) {
  char word[12];
  bool qualified = false;
  advance(lexer);
  for (;;) {
    int32_t first = lexer->lookahead;
    if (!is_ident_start(first)) return false;
    read_word(lexer, word, sizeof word);
    if (!is_upper(first)) break;
    if (lexer->lookahead != '.') return false;
    advance(lexer);
    qualified = true;
  }
  if (lexer->lookahead != '|') return false;
  if (!qualified) {
    // `[e|`, `[d|`, `[t|` and `[p|` are quotations
    if (word[1] == '\0' && strchr("edtp", word[0]) != NULL) return false;
    for (unsigned i = 0; HASKELL_KEYWORDS[i] != NULL; i++) {
      if (strcmp(word, HASKELL_KEYWORDS[i]) == 0) return false;
    }
  }
  advance(lexer);
  lexer->mark_end(lexer);
  lexer->result_symbol = QUASI_QUOTE_START;
  return true;
}

static bool scan_quasi_quote_body(TSLexer *lexer) {
  bool content = false;
  for (;;) {
    if (lexer->eof(lexer)) break;
    if (lexer->lookahead == '|') {
      lexer->mark_end(lexer);
      advance(lexer);
      if (lexer->lookahead == ']') {
        if (!content) return false;
        lexer->result_symbol = QUASI_QUOTE_BODY;
        return true;
      }
      content = true;
      continue;
    }
    advance(lexer);
    content = true;
  }
  if (!content) return false;
  lexer->mark_end(lexer);
  lexer->result_symbol = QUASI_QUOTE_BODY;
  return true;
}

// ---------------------------------------------------------------------------
// The scanner

// `yield e`: the word, a blank, and what can start an expression on the same
// line.  The token is the word; the position is on its first character.
static bool scan_yield(TSLexer *lexer) {
  const char *word = "yield";
  for (unsigned i = 0; word[i] != 0; i++) {
    if (lexer->lookahead != word[i]) return false;
    advance(lexer);
  }
  if (is_ident_char(lexer->lookahead)) return false;
  lexer->mark_end(lexer);
  bool space = false;
  while (lexer->lookahead == ' ' || lexer->lookahead == '\t') {
    space = true;
    advance(lexer);
  }
  if (!space) return false;
  int32_t c = lexer->lookahead;
  if (c == '-') {
    advance(lexer);
    c = lexer->lookahead;
  }
  if (!opens_operand(c)) return false;
  lexer->result_symbol = YIELD_KEYWORD;
  return true;
}

// A clause of a `try`: the word, and behind it on the same line the bracket
// that opens its head or its block.  The token is the word.
static bool scan_clause(TSLexer *lexer, const char *word, int32_t open, int symbol) {
  for (unsigned i = 0; word[i] != 0; i++) {
    if (lexer->lookahead != word[i]) return false;
    advance(lexer);
  }
  if (is_ident_char(lexer->lookahead)) return false;
  lexer->mark_end(lexer);
  while (lexer->lookahead == ' ' || lexer->lookahead == '\t') advance(lexer);
  if (lexer->lookahead != open) return false;
  lexer->result_symbol = symbol;
  return true;
}

static bool scan(Scanner *scanner, TSLexer *lexer, const bool *valid) {
  bool recovering = valid[ERROR_SENTINEL];

  if (!recovering) {
    if (valid[STRING_CONTENT] || valid[STRING_END]) {
      if (scanner->depth == 0) scanner->triple[scanner->depth++] = false;
      return scan_inside_string(scanner, lexer);
    }
    if (valid[QUASI_QUOTE_BODY]) return scan_quasi_quote_body(lexer);

    if (scanner->pending_semicolon && valid[AUTOMATIC_SEMICOLON] &&
        scanner->pending_column == (uint16_t)lexer->get_column(lexer)) {
      scanner->pending_semicolon = false;
      lexer->mark_end(lexer);
      lexer->result_symbol = AUTOMATIC_SEMICOLON;
      return true;
    }

    // type arguments: the `<` touches the token before it
    if (lexer->lookahead == '<' && valid[TIGHT_LT]) {
      advance(lexer);
      if (is_symbol(lexer->lookahead)) return false;
      lexer->mark_end(lexer);
      lexer->result_symbol = TIGHT_LT;
      return true;
    }

    // the result of an action: the `?` touches the operand before it
    if (lexer->lookahead == '?' && valid[BIND_MARK]) {
      advance(lexer);
      lexer->mark_end(lexer);
      if (lexer->lookahead == '.') {
        advance(lexer);
        if (!is_ident_start(lexer->lookahead) || is_upper(lexer->lookahead)) return false;
      } else if (is_symbol(lexer->lookahead)) {
        return false;
      }
      lexer->result_symbol = BIND_MARK;
      return true;
    }
  }

  // A token of no width ends here, whatever is read to decide on it.
  lexer->mark_end(lexer);

  bool newline = false;
  bool space = false;
  while (is_space(lexer->lookahead)) {
    if (lexer->lookahead == '\n') newline = true;
    space = true;
    skip(lexer);
  }
  int32_t c = lexer->lookahead;
  bool semicolon = !recovering && valid[AUTOMATIC_SEMICOLON];

  if (c == '/') {
    advance(lexer);
    if (lexer->lookahead == '*') {
      advance(lexer);
      if (finish_block_comment(lexer)) newline = true;
      lexer->mark_end(lexer);
      scanner->pending_semicolon = false;
      if (semicolon) {
        // The comment is returned first; if the statement ends here, its
        // semicolon comes with the next call.
        uint16_t column = (uint16_t)lexer->get_column(lexer);
        if (!next_token_continues(lexer, &newline) && newline) {
          scanner->pending_semicolon = true;
          scanner->pending_column = column;
        }
      }
      lexer->result_symbol = BLOCK_COMMENT;
      return true;
    }
    if (lexer->lookahead == '/' && semicolon) {
      // the grammar reads the line comment; what follows it decides
      finish_line(lexer);
      if (!next_token_continues(lexer, &newline) && newline) {
        lexer->result_symbol = AUTOMATIC_SEMICOLON;
        return true;
      }
    }
    return false;
  }

  // After a syntax error every token is asked for.  Only a string is
  // started then, so that its text is not read as code.
  if (recovering) return c == '"' && scan_string_start(scanner, lexer);

  if (c == '>' && valid[CLOSE_ANGLE]) {
    advance(lexer);
    lexer->mark_end(lexer);
    lexer->result_symbol = CLOSE_ANGLE;
    return true;
  }

  if (c == '.') {
    // a line that starts with an operator continues the one before
    if (!space || !valid[LEADING_DOT]) return false;
    advance(lexer);
    if (!is_ident_start(lexer->lookahead) || is_upper(lexer->lookahead)) return false;
    lexer->mark_end(lexer);
    lexer->result_symbol = LEADING_DOT;
    return true;
  }

  if (c == 'y' && valid[YIELD_KEYWORD] && !(semicolon && newline)) return scan_yield(lexer);

  if (c == 'c' && valid[CATCH_KEYWORD] && !newline) return scan_clause(lexer, "catch", '(', CATCH_KEYWORD);
  if (c == 'f' && valid[FINALLY_KEYWORD] && !newline) return scan_clause(lexer, "finally", '{', FINALLY_KEYWORD);

  if (semicolon && newline) {
    if (c == '(' || c == '[' || c == '"' || !continues_statement(lexer)) {
      lexer->result_symbol = AUTOMATIC_SEMICOLON;
      return true;
    }
    return false;
  }

  if (c == '(' && valid[LAMBDA_MARKER]) {
    if (!starts_lambda(lexer)) return false;
    lexer->result_symbol = LAMBDA_MARKER;
    return true;
  }

  if (c == '"' && valid[STRING_START]) return scan_string_start(scanner, lexer);

  if (c == '[' && valid[QUASI_QUOTE_START]) return scan_quasi_quote_start(lexer);

  return false;
}

void *tree_sitter_curly_external_scanner_create(void) {
  return calloc(1, sizeof(Scanner));
}

void tree_sitter_curly_external_scanner_destroy(void *payload) {
  free(payload);
}

unsigned tree_sitter_curly_external_scanner_serialize(void *payload, char *buffer) {
  Scanner *scanner = (Scanner *)payload;
  unsigned size = 0;
  buffer[size++] = (char)scanner->pending_semicolon;
  buffer[size++] = (char)(scanner->pending_column & 0xFF);
  buffer[size++] = (char)(scanner->pending_column >> 8);
  buffer[size++] = (char)scanner->depth;
  for (unsigned i = 0; i < scanner->depth; i++) buffer[size++] = (char)scanner->triple[i];
  return size;
}

void tree_sitter_curly_external_scanner_deserialize(void *payload, const char *buffer, unsigned length) {
  Scanner *scanner = (Scanner *)payload;
  scanner->pending_semicolon = false;
  scanner->pending_column = 0;
  scanner->depth = 0;
  if (length < 4) return;
  scanner->pending_semicolon = buffer[0] != 0;
  scanner->pending_column = (uint16_t)((uint8_t)buffer[1] | ((uint8_t)buffer[2] << 8));
  scanner->depth = (uint8_t)buffer[3];
  if (scanner->depth > MAX_STRING_DEPTH) scanner->depth = MAX_STRING_DEPTH;
  for (unsigned i = 0; i < scanner->depth && 4 + i < length; i++) {
    scanner->triple[i] = buffer[4 + i] != 0;
  }
}

bool tree_sitter_curly_external_scanner_scan(void *payload, TSLexer *lexer, const bool *valid_symbols) {
  return scan((Scanner *)payload, lexer, valid_symbols);
}
