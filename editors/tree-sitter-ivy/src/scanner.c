// External scanner for Ivy.
//
// Lexes the tokens a regular expression can't:
//
// - BLOCK_COMMENT: `{- … -}`, which nests like the Rust lexer's
//   skip_block_comment.
// - INTERPOLATION_START: the `{` that opens a hole inside a string. The scanner
//   runs before the generated lexer, so it has to claim this `{` itself;
//   otherwise `"{-x}"` would be read as a comment instead of a hole holding -x.
//
// The scanner keeps no state between tokens.

#include "tree_sitter/parser.h"

enum TokenType {
  BLOCK_COMMENT,
  INTERPOLATION_START,
  // Never appears in the grammar, so it is valid only during error recovery,
  // when tree-sitter marks every token as valid.
  ERROR_SENTINEL,
};

void *tree_sitter_ivy_external_scanner_create(void) { return NULL; }

void tree_sitter_ivy_external_scanner_destroy(void *payload) { (void)payload; }

unsigned tree_sitter_ivy_external_scanner_serialize(void *payload, char *buffer) {
  (void)payload;
  (void)buffer;
  return 0;
}

void tree_sitter_ivy_external_scanner_deserialize(void *payload, const char *buffer, unsigned length) {
  (void)payload;
  (void)buffer;
  (void)length;
}

static bool is_whitespace(int32_t c) { return c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f' || c == '\v'; }

// Called with the lexer just past the opening `{-`. Consumes up to and
// including the matching `-}`. Returns false at end of input, so an
// unterminated comment is an error, as it is in the Rust lexer.
static bool scan_block_comment_body(TSLexer *lexer) {
  unsigned depth = 1;
  while (depth > 0) {
    if (lexer->eof(lexer)) {
      return false;
    }
    if (lexer->lookahead == '{') {
      lexer->advance(lexer, false);
      if (lexer->lookahead == '-') {
        lexer->advance(lexer, false);
        depth++;
      }
    } else if (lexer->lookahead == '-') {
      lexer->advance(lexer, false);
      if (lexer->lookahead == '}') {
        lexer->advance(lexer, false);
        depth--;
      }
    } else {
      lexer->advance(lexer, false);
    }
  }
  return true;
}

bool tree_sitter_ivy_external_scanner_scan(void *payload, TSLexer *lexer, const bool *valid_symbols) {
  (void)payload;

  if (valid_symbols[ERROR_SENTINEL]) {
    return false;
  }

  // Inside a string, whitespace is string content and `{` always opens a
  // hole, so there are no comments to look for.
  if (valid_symbols[INTERPOLATION_START]) {
    if (lexer->lookahead != '{') {
      return false;
    }
    lexer->advance(lexer, false);
    lexer->result_symbol = INTERPOLATION_START;
    return true;
  }

  if (!valid_symbols[BLOCK_COMMENT]) {
    return false;
  }

  while (is_whitespace(lexer->lookahead)) {
    lexer->advance(lexer, true);
  }
  if (lexer->lookahead != '{') {
    return false;
  }
  lexer->advance(lexer, false);
  if (lexer->lookahead != '-') {
    return false;
  }
  lexer->advance(lexer, false);
  if (!scan_block_comment_body(lexer)) {
    return false;
  }
  lexer->result_symbol = BLOCK_COMMENT;
  return true;
}
