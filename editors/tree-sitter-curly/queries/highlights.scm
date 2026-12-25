; Highlighting for curly, with the capture names of nvim-treesitter.

; Names

(identifier) @variable

((identifier) @keyword.repeat
  (#any-of? @keyword.repeat "break" "continue"))

(wildcard) @variable.builtin

(module) @module
(module_name) @module

(constructor) @constructor

((constructor) @boolean
  (#any-of? @boolean "True" "False"))

(type_identifier) @type
(type_variable) @variable.parameter

(field_identifier) @variable.member

(escaped_identifier) @variable

; Functions

(function_declaration
  name: (identifier) @function)

(function_declaration
  name: (escaped_identifier) @function)

(function_declaration
  name: (parenthesized_operator (operator) @function))

(operator_pattern (operator) @function)

(call_expression
  function: (identifier) @function.call)

(call_expression
  function: (qualified_identifier (identifier) @function.call))

(trailing_block_call
  function: (identifier) @function.call)

(trailing_block_call
  function: (qualified_identifier (identifier) @function.call))

(type_application
  function: (identifier) @function.call)

(parameter
  pattern: (identifier) @variable.parameter)

(lambda_expression
  parameter: (identifier) @variable.parameter)

(block_parameters
  parameter: (identifier) @variable.parameter)

; Attributes

(attribute
  "@" @attribute
  name: (identifier) @attribute)

; Operators and punctuation

[
  (operator)
  (constructor_operator)
  (escaped_operator)
] @operator

[
  "="
  "=>"
  "->"
  "<-"
  "|"
  ".."
  "..."
  "-"
] @operator

(strictness) @operator
(bang_pattern "!" @operator)
(as_pattern "@" @operator)
(all_members) @operator

[ "(" ")" "[" "]" "{" "}" ] @punctuation.bracket

(type_arguments [ "<" ">" ] @punctuation.bracket)
(type_parameters [ "<" ">" ] @punctuation.bracket)

[ "," ";" ":" ] @punctuation.delimiter

(bind_expression "?" @operator)
(field_expression "." @punctuation.delimiter)
(field_assignment "." @punctuation.delimiter)

; Keywords

[
  "class"
  "data"
  "family"
  "instance"
  "newtype"
  "type"
  "deriving"
  "stock"
  "anyclass"
  "via"
  "forall"
  "where"
  "pattern"
  "infix"
  "infixl"
  "infixr"
] @keyword

[ "let" "var" "do" ] @keyword

"fn" @keyword.function

[ "import" "module" "as" "hiding" ] @keyword.import

[ "export" "opaque" ] @keyword.modifier

[ "if" "else" "match" ] @keyword.conditional

[ "for" "in" "while" ] @keyword.repeat

[ "return" "yield" ] @keyword.return

[ "try" "catch" "finally" ] @keyword.exception

; Literals

(integer) @number
(float) @number.float
(char) @character

(string) @string
(escape_sequence) @string.escape

(interpolation
  "${" @punctuation.special
  "}" @punctuation.special) @none

(show_interpolation
  "#{" @punctuation.special
  "}" @punctuation.special) @none

; Template Haskell

(splice
  "$" @punctuation.special)

[ "[|" "[t|" "|]" ] @punctuation.special

(name_quote [ "'" "''" ] @punctuation.special)
(promoted_type "'" @punctuation.special)

(quasi_quote_start) @function.macro
(quasi_quote_body) @string.special

; Comments and pragmas

[
  (line_comment)
  (block_comment)
] @comment @spell

(doc_comment) @comment.documentation @spell

(pragma) @keyword.directive
