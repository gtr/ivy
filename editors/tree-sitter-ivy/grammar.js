/**
 * @file a statically typed functional programming language with hindley-milner type inference
 * @author Dibri Nsofor
 * @license BSD 3-Clause
 */

/// <reference types="tree-sitter-cli/dsl" />
// @ts-check

export default grammar({
  name: "ivy",

  rules: {
    // TODO: add the actual grammar rules
    source_file: $ => "hello"
  }
});
