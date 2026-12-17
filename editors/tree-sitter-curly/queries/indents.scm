; Indentation for the indent module of nvim-treesitter.

[
  (block)
  (trailing_block)
  (match_body)
  (declaration_list)
  (constructor_list)
  (field_declaration_list)
  (type_family_body)
  (entity_list)
  (record_fields)
  (record_update)
  (arguments)
  (parameters)
  (pattern_arguments)
  (constructor_fields)
  (attribute_arguments)
  (match_subjects)
  (condition)
  (list_expression)
  (list_pattern)
  (list_comprehension)
  (range_expression)
  (tuple_expression)
  (tuple_pattern)
  (parenthesized_expression)
  (type_arguments)
  (type_parameters)
] @indent.begin

[ "}" ")" "]" ] @indent.branch @indent.end

(type_arguments ">" @indent.branch @indent.end)
(type_parameters ">" @indent.branch @indent.end)

[
  (line_comment)
  (doc_comment)
  (block_comment)
  (string)
] @indent.auto
