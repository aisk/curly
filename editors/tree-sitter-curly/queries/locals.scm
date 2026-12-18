; Scopes, definitions and references, with the capture names of nvim-treesitter.

[
  (source_file)
  (function_declaration)
  (block)
  (trailing_block)
  (lambda_expression)
  (match_arm)
  (list_comprehension)
  (for_expression)
  (catch_clause)
  (class_declaration)
  (instance_declaration)
] @local.scope

(function_declaration
  name: (identifier) @local.definition.function)

(parameter
  pattern: (identifier) @local.definition.parameter)

(lambda_expression
  parameter: (identifier) @local.definition.parameter)

(block_parameters
  parameter: (identifier) @local.definition.parameter)

(let_declaration
  pattern: (identifier) @local.definition.var)

(bind_statement
  pattern: (identifier) @local.definition.var)

(variable_declaration
  name: (identifier) @local.definition.var)

(binding
  pattern: (identifier) @local.definition.var)

(catch_clause
  pattern: (identifier) @local.definition.var)

(type_parameter
  name: (type_variable) @local.definition.type)

(import_declaration
  alias: (module_name) @local.definition.namespace)

(identifier) @local.reference
(type_variable) @local.reference
