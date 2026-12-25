/**
 * @file tree-sitter grammar for curly
 *
 * The grammar follows the hand-written parser of the translator.  What a
 * context-free grammar cannot express is done by the external scanner
 * (src/scanner.c): line breaks that end a statement, the `<` that opens type
 * arguments and the `>` that closes them, the parenthesis that starts the
 * parameters of a lambda, the `?` that takes the result of an action,
 * strings with `${}`, quasi-quotes and nested block comments.
 */

/// <reference types="tree-sitter-cli/dsl" />
// @ts-check

// The characters operators are made of.  src/scanner.c has the same set.
const SYM = '!#$%&*+.\\/<=>?@\\\\^|\\-~:\\u00D7\\u00F7\\u2190-\\u22FF\\u27F0-\\u27FF\\u2900-\\u2AFF';
const LOWER = '_\\p{Ll}\\p{Lo}\\p{Lm}';
const UPPER = '\\p{Lu}\\p{Lt}';
const REST = "[\\p{L}\\p{N}_']*";

const VAR_ID = new RegExp(`[${LOWER}]${REST}`, 'u');
const CON_ID = new RegExp(`[${UPPER}]${REST}`, 'u');
const OPERATOR = new RegExp(`[${SYM}]+`, 'u');

/** One or more `rule`, separated by commas. */
function sep1(rule) {
  return seq(rule, repeat(seq(',', rule)));
}

/** One or more `rule`, separated by commas, with an optional comma at the end. */
function commaSep1(rule) {
  return seq(rule, repeat(seq(',', rule)), optional(','));
}

/** Any number of `rule`, separated by commas, with an optional comma at the end. */
function commaSep(rule) {
  return optional(commaSep1(rule));
}

module.exports = grammar({
  name: 'curly',

  externals: $ => [
    $._automatic_semicolon,
    $._tight_lt,
    $._close_angle,
    $._lambda_marker,
    $._leading_dot,
    $.block_comment,
    $._string_start,
    $.string_content,
    $.escape_sequence,
    $._interpolation_start,
    $._string_end,
    $.quasi_quote_start,
    $.quasi_quote_body,
    $._yield_keyword,
    $._bind_mark,
    $._show_interpolation_start,
    $._catch_keyword,
    $._finally_keyword,
    $._error_sentinel,
  ],

  extras: $ => [
    /[\s\uFEFF]/,
    $.line_comment,
    $.doc_comment,
    $.block_comment,
  ],

  word: $ => $.identifier,

  conflicts: $ => [
    // `Con<a>(a)` is a constructor with type parameters, `Con<a> :+: b` an
    // infix constructor whose first field is the type `Con<a>`.
    [$.constructor_declaration, $._atype],
    // `for (let x <- xs) { … }` is a loop, `for(xs) { … }` a call of a
    // function with that name.
    [$.for_expression, $._named],
    // `try { … } catch (e: T) { … }` is a statement, `try { … }` alone a
    // call of a function with that name.
    [$.try_expression, $._named],
  ],

  rules: {
    source_file: $ => seq(
      repeat(';'),
      optional(seq(
        $._top_item,
        repeat(seq($._terminator, $._top_item)),
        optional($._terminator),
      )),
    ),

    // A statement ends at a `;` or at a line break the scanner accepts.
    _terminator: $ => seq(choice($._automatic_semicolon, ';'), repeat(';')),

    _top_item: $ => choice(
      $.pragma,
      $.module_header,
      $.import_declaration,
      $.export_list,
      $._declaration,
      $.splice,
      $.quasi_quote,
    ),

    pragma: _ => token(seq('{-#', /([^#]|#+[^#\-]|#+-[^}])*/, /#+-\}/)),

    // ---------------------------------------------------------------------
    // Modules

    module_header: $ => seq(optional('export'), 'module', field('name', $.module_name)),

    module_name: $ => choice(
      $._con_id,
      seq($._qualifier, $._immediate_con_id),
    ),

    import_declaration: $ => seq(
      optional('export'),
      'import',
      field('module', $.module_name),
      optional(seq('as', field('alias', $.module_name))),
      optional('hiding'),
      optional(field('names', $.entity_list)),
    ),

    export_list: $ => seq('export', $.entity_list),

    entity_list: $ => seq('{', commaSep($.entity), '}'),

    entity: $ => seq(
      optional(choice('type', 'pattern')),
      field('name', $._entity_name),
      optional(field('members', $.entity_members)),
    ),

    entity_members: $ => seq('(', choice($.all_members, commaSep($._entity_name)), ')'),

    all_members: _ => '..',

    _entity_name: $ => choice(
      $.identifier,
      $.qualified_identifier,
      $.constructor,
      $.qualified_constructor,
      $.escaped_identifier,
      $.parenthesized_operator,
    ),

    // ---------------------------------------------------------------------
    // Declarations

    _declaration: $ => choice(
      $.function_declaration,
      $.let_declaration,
      $.fixity_declaration,
      $.data_declaration,
      $.type_declaration,
      $.class_declaration,
      $.instance_declaration,
    ),

    modifiers: $ => choice(
      seq(
        repeat1(seq($.attribute, optional($._automatic_semicolon))),
        optional('export'),
        optional('opaque'),
      ),
      seq('export', optional('opaque')),
    ),

    attribute: $ => seq(
      '@',
      field('name', choice($.identifier, alias('foreign', $.identifier))),
      optional(field('arguments', $.attribute_arguments)),
    ),

    attribute_arguments: $ => seq(token.immediate('('), commaSep($._attribute_argument), ')'),

    _attribute_argument: $ => seq($._type, repeat(seq('|', $._type))),

    function_declaration: $ => seq(
      optional($.modifiers),
      'fn',
      field('name', choice($.identifier, $.escaped_identifier, $.parenthesized_operator)),
      optional(field('type_parameters', $.type_parameters)),
      field('parameters', $.parameters),
      optional(seq(':', field('return_type', $._type))),
      choice(
        seq(optional($.where_clause), optional($._function_body)),
        seq(alias($._where_clause_comma, $.where_clause), $._function_body),
      ),
    ),

    _function_body: $ => choice(
      seq('=', field('body', $._expression)),
      field('body', $.block),
    ),

    type_parameters: $ => seq(
      alias($._tight_lt, '<'),
      commaSep1($.type_parameter),
      alias($._close_angle, '>'),
    ),

    type_parameter: $ => seq(
      field('name', alias($.identifier, $.type_variable)),
      optional(seq(':', field('kind', $._type))),
    ),

    parameters: $ => seq('(', commaSep($.parameter), ')'),

    parameter: $ => seq(
      field('pattern', $._pattern),
      optional(seq(':', field('type', $._type))),
    ),

    where_clause: $ => seq('where', optional($._constraints_comma), $._btype),

    // A comma behind the last constraint, which only a body can follow: a
    // line break behind it never ends the declaration.
    _where_clause_comma: $ => seq('where', $._constraints_comma),

    _constraints_comma: $ => choice(
      seq($._btype, ','),
      seq($._constraints_comma, $._btype, ','),
    ),

    let_declaration: $ => seq(
      optional($.modifiers),
      'let',
      field('pattern', choice($._pattern, alias($.parenthesized_operator, $.operator_pattern))),
      optional(seq(
        ':',
        field('type', $._type),
        optional(choice($.where_clause, alias($._where_clause_comma, $.where_clause))),
      )),
      optional(seq(
        '=',
        field('value', $._expression),
        optional(seq('else', field('else', $.block))),
      )),
    ),

    fixity_declaration: $ => seq(
      choice('infix', 'infixl', 'infixr'),
      optional(field('precedence', $.integer)),
      sep1(field('operator', choice($._operator_name, $.escaped_identifier))),
    ),

    data_declaration: $ => seq(
      optional($.modifiers),
      choice('data', 'newtype'),
      optional('instance'),
      field('name', $._btype),
      optional(field('fields', $.constructor_fields)),
      optional($._data_tail),
    ),

    // The `deriving` clauses and the body.  A clause with a comma behind
    // its last class is followed by another clause or by the body.
    _data_tail: $ => choice(
      field('body', choice($.constructor_list, $.field_declaration_list)),
      seq($.deriving_clause, optional($._data_tail)),
      seq(alias($._deriving_clause_comma, $.deriving_clause), $._data_tail),
    ),

    constructor_list: $ => seq('{', commaSep1($.constructor_declaration), '}'),

    constructor_declaration: $ => choice(
      seq(
        field('name', choice($.constructor, $.parenthesized_operator)),
        optional(field('type_parameters', $.type_arguments)),
        optional(field('fields', choice($.constructor_fields, $.field_declaration_list))),
        optional(seq(':', field('result', $._type))),
        optional($.constructor_context),
      ),
      seq(
        $._operand_field,
        field('name', $._constructor_operator),
        $._operand_field,
        optional($.constructor_context),
      ),
    ),

    constructor_fields: $ => seq('(', commaSep($._field), ')'),

    field_declaration_list: $ => seq('{', commaSep1($.field_declaration), '}'),

    field_declaration: $ => seq(
      field('name', alias($.identifier, $.field_identifier)),
      ':',
      $._field,
    ),

    _field: $ => seq(optional($.attribute), optional($.strictness), field('type', $._type)),

    _operand_field: $ => seq(optional($.attribute), optional($.strictness), field('type', $._tapp)),

    strictness: _ => '!',

    constructor_context: $ => seq('where', '(', commaSep($._btype), ')'),

    deriving_clause: $ => seq(
      'deriving',
      optional(field('strategy', choice('stock', 'anyclass', 'newtype'))),
      choice(
        seq(optional($._classes_comma), $._class_reference),
        seq('(', commaSep($._type), ')', 'via', field('via', $._btype)),
      ),
    ),

    _deriving_clause_comma: $ => seq(
      'deriving',
      optional(field('strategy', choice('stock', 'anyclass', 'newtype'))),
      $._classes_comma,
    ),

    _classes_comma: $ => choice(
      seq($._class_reference, ','),
      seq($._classes_comma, $._class_reference, ','),
    ),

    _class_reference: $ => choice(
      alias($.constructor, $.type_identifier),
      $.qualified_type,
      alias($._class_application, $.generic_type),
    ),

    _class_application: $ => seq(
      choice(alias($.constructor, $.type_identifier), $.qualified_type),
      $.type_arguments,
    ),

    // `type T = …`, `type family F<a> { … }`, `type instance F<Int> = Bool`
    // and the associated types of classes and instances.
    type_declaration: $ => seq(
      optional($.modifiers),
      'type',
      optional(choice('family', 'instance')),
      field('name', $._btype),
      optional(seq(':', field('kind', $._type))),
      optional(seq('=', field('value', $._type))),
      optional(field('body', $.type_family_body)),
    ),

    type_family_body: $ => seq(
      '{',
      repeat(';'),
      optional(seq(
        $.type_equation,
        repeat(seq($._terminator, $.type_equation)),
        optional($._terminator),
      )),
      '}',
    ),

    type_equation: $ => seq(field('left', $._btype), '=', field('right', $._type)),

    class_declaration: $ => seq(
      optional($.modifiers),
      'class',
      field('name', $._btype),
      choice(
        seq(optional($.where_clause), optional(field('body', $.declaration_list))),
        seq(alias($._where_clause_comma, $.where_clause), field('body', $.declaration_list)),
      ),
    ),

    instance_declaration: $ => seq(
      optional($.modifiers),
      'instance',
      choice(
        seq(
          field('type', $._btype),
          choice(
            seq(optional($.where_clause), optional(field('body', $.declaration_list))),
            seq(alias($._where_clause_comma, $.where_clause), field('body', $.declaration_list)),
          ),
        ),
        seq(
          'deriving',
          optional(field('strategy', choice('stock', 'anyclass', 'newtype'))),
          field('type', $._btype),
          optional(seq('via', field('via', $._btype))),
          optional($.where_clause),
        ),
      ),
    ),

    declaration_list: $ => seq(
      '{',
      repeat(';'),
      optional(seq(
        $._member,
        repeat(seq($._terminator, $._member)),
        optional($._terminator),
      )),
      '}',
    ),

    _member: $ => choice(
      $.function_declaration,
      $.let_declaration,
      $.fixity_declaration,
      $.type_declaration,
      $.data_declaration,
    ),

    // ---------------------------------------------------------------------
    // Types

    _type: $ => choice(
      $.forall_type,
      $.constrained_type,
      $.function_type,
      $._btype,
    ),

    forall_type: $ => prec.right(seq('forall', $.type_parameters, $._type)),

    constrained_type: $ => prec.right(seq(field('context', $._btype), '=>', $._type)),

    function_type: $ => prec.right(seq(
      field('parameters', $._btype),
      '->',
      field('result', $._type),
    )),

    _btype: $ => choice($.infix_type, $._tapp),

    infix_type: $ => seq($._tapp, repeat1(seq(field('operator', $._operator), $._tapp))),

    _tapp: $ => choice($.generic_type, $._atype),

    generic_type: $ => seq($._atype, $.type_arguments),

    type_arguments: $ => seq(
      alias($._tight_lt, '<'),
      commaSep1(choice($._type, $.kinded_type)),
      alias($._close_angle, '>'),
    ),

    kinded_type: $ => seq($._type, ':', field('kind', $._type)),

    _atype: $ => choice(
      alias($.constructor, $.type_identifier),
      $.qualified_type,
      alias($.identifier, $.type_variable),
      $.escaped_identifier,
      $.wildcard,
      $.integer,
      $.float,
      $.char,
      $.string,
      $.quasi_quote,
      $.splice,
      $.promoted_type,
      $.list_type,
      $.unit_type,
      $.tuple_type_constructor,
      $.parenthesized_operator,
      $.function_type_constructor,
      $.parenthesized_type,
      $.tuple_type,
      $.kind_annotation,
    ),

    qualified_type: $ => seq(
      alias($._qualifier, $.module),
      alias($._immediate_con_id, $.type_identifier),
    ),

    promoted_type: $ => seq(
      "'",
      choice($.list_type, $.unit_type, $.parenthesized_type, $.tuple_type),
    ),

    list_type: $ => seq('[', commaSep(choice($._type, $.spread_type)), ']'),

    spread_type: $ => seq('...', $._type),

    unit_type: _ => seq('(', ')'),

    tuple_type_constructor: _ => seq('(', repeat1(','), ')'),

    function_type_constructor: _ => seq('(', '->', ')'),

    parenthesized_type: $ => seq('(', $._type, ')'),

    tuple_type: $ => seq('(', $._type, repeat1(seq(',', $._type)), ')'),

    kind_annotation: $ => seq('(', $._type, ':', field('kind', $._type), ')'),

    // ---------------------------------------------------------------------
    // Statements

    block: $ => seq('{', optional($._statements), '}'),

    // A block that is a value: `do { … }`.
    do_expression: $ => seq('do', field('body', $.block)),

    // The block after a call; it can start with the parameters of a function.
    trailing_block: $ => seq(
      '{',
      repeat($.block_parameters),
      optional($._statements),
      '}',
    ),

    block_parameters: $ => prec(2, choice(
      seq(field('parameter', choice($.identifier, $.wildcard)), '=>'),
      seq($._lambda_marker, field('parameters', $.parameters), '=>'),
    )),

    _statements: $ => choice(
      repeat1(';'),
      seq(
        repeat(';'),
        $._statement,
        repeat(seq($._terminator, $._statement)),
        optional($._terminator),
      ),
    ),

    _statement: $ => choice(
      $.let_declaration,
      $.bind_statement,
      $.function_declaration,
      $.fixity_declaration,
      $.variable_declaration,
      $.assignment,
      $.yield_statement,
      $._expression,
    ),

    // `yield e` adds a value to the list of the loop around it.  The word is
    // a keyword only in the body of a loop whose value is used, which a
    // grammar without context cannot know; the scanner goes by the form:
    // `yield` at the start of a statement, a blank, and the start of an
    // expression on the same line.  `yield(x)` is read as a call, which it
    // is in a loop that is a statement.
    yield_statement: $ => prec.right(seq(
      alias($._yield_keyword, 'yield'),
      field('value', $._expression),
    )),

    bind_statement: $ => seq(
      'let',
      field('pattern', $._pattern),
      optional(seq(':', field('type', $._type))),
      '<-',
      field('value', $._expression),
    ),

    variable_declaration: $ => seq(
      'var',
      field('name', $.identifier),
      optional(seq(':', field('type', $._type))),
      '=',
      field('value', $._expression),
    ),

    assignment: $ => seq(field('left', $.identifier), '=', field('right', $._expression)),

    // ---------------------------------------------------------------------
    // Expressions

    _expression: $ => choice($.infix_expression, $._operand),

    // Operators are not nested: their precedence is not known to the parser.
    infix_expression: $ => seq(
      repeat1(seq($._closed, field('operator', $._operator))),
      $._operand,
    ),

    _operand: $ => choice($._closed, $._open),

    // Expressions that extend as far to the right as possible.
    _open: $ => choice(
      $.lambda_expression,
      $.if_expression,
      $.return_expression,
      $.while_expression,
      $.for_expression,
      $.try_expression,
    ),

    lambda_expression: $ => prec.right(choice(
      seq(
        field('parameter', choice($.identifier, $.wildcard)),
        '=>',
        field('body', $._expression),
      ),
      seq(
        $._lambda_marker,
        field('parameters', $.parameters),
        '=>',
        field('body', $._expression),
      ),
    )),

    if_expression: $ => prec.right(seq(
      'if',
      field('condition', $.condition),
      field('consequence', $._branch),
      optional(seq('else', field('alternative', $._branch))),
    )),

    condition: $ => seq('(', commaSep1($._qualifier_item), ')'),

    _branch: $ => choice($._expression, $.assignment, $.yield_statement),

    return_expression: $ => prec.right(seq('return', optional($._expression))),

    while_expression: $ => seq('while', field('condition', $.condition), field('body', $.block)),

    // Where both a loop and a call of a function named `for` with a trailing
    // block can be read, as in `f(for (let (a, b) <- xs) { … })`, it is the
    // loop.
    for_expression: $ => prec.dynamic(1, seq(
      'for',
      field('condition', alias($._for_condition, $.condition)),
      field('body', $.block),
    )),

    // `try { … } catch (e: T) { … } finally { … }`, with at least one clause.
    // A clause begins on the line of the `}` in front of it: the scanner
    // reads `catch` in front of a `(` and `finally` in front of a `{` there
    // as the keywords, and everywhere else the three words are names.
    try_expression: $ => prec.dynamic(1, prec.right(seq(
      'try',
      field('body', $.block),
      choice(
        seq(repeat1($.catch_clause), optional($.finally_clause)),
        $.finally_clause,
      ),
    ))),

    catch_clause: $ => seq(
      alias($._catch_keyword, 'catch'),
      '(',
      field('pattern', $._pattern),
      optional(seq(':', field('type', $._type))),
      ')',
      field('body', $.block),
    ),

    finally_clause: $ => seq(
      alias($._finally_keyword, 'finally'),
      field('body', $.block),
    ),

    _for_condition: $ => seq(
      '(',
      $.binding,
      repeat(seq(',', $._qualifier_item)),
      optional(','),
      ')',
    ),

    _qualifier_item: $ => choice($.binding, $._expression),

    // `let p <- e` takes the elements of a collection, `let p = e` holds if
    // the pattern fits.
    binding: $ => seq(
      'let',
      field('pattern', $._pattern),
      optional(seq(':', field('type', $._type))),
      choice('<-', '='),
      field('value', $._expression),
    ),

    _closed: $ => choice(
      $._postfix,
      $.trailing_block_call,
      $.record_expression,
      $.negation,
    ),

    negation: $ => seq('-', choice($._postfix, $.trailing_block_call, $.record_expression)),

    _postfix: $ => choice(
      $._primary,
      $.call_expression,
      $.field_expression,
      $.type_application,
      $.bind_expression,
    ),

    // `act(x)?`: the result of an action.  The `?` touches what is in front
    // of it, and no other operator character follows it, except for the dot
    // of a field.
    // A `?` after the wildcard `_` is an operator.
    bind_expression: $ => seq(
      field('action', $._marked),
      alias($._bind_mark, '?'),
    ),

    _marked: $ => choice(
      $._named,
      $.call_expression,
      $.field_expression,
      $.type_application,
      $.bind_expression,
    ),

    call_expression: $ => seq(
      field('function', $._postfix),
      field('arguments', $.arguments),
    ),

    arguments: $ => seq('(', commaSep($._expression), ')'),

    field_expression: $ => seq(
      field('value', $._postfix),
      choice(token.immediate('.'), $._leading_dot),
      field('field', alias($.identifier, $.field_identifier)),
    ),

    type_application: $ => seq(
      field('function', $._postfix),
      field('type_arguments', $.type_arguments),
    ),

    trailing_block_call: $ => seq(
      field('function', $._postfix),
      field('block', $.trailing_block),
    ),

    record_expression: $ => prec(1, seq(
      field('constructor', choice($.constructor, $.qualified_constructor)),
      field('fields', $.record_fields),
    )),

    record_fields: $ => seq('{', commaSep($.field_assignment), '}'),

    field_assignment: $ => seq(
      field('field', $._field_path),
      optional(seq('=', field('value', $._expression))),
    ),

    _field_path: $ => seq(
      choice(alias($.identifier, $.field_identifier), $.qualified_identifier),
      repeat(seq(token.immediate('.'), alias($.identifier, $.field_identifier))),
    ),

    _primary: $ => choice($._named, $.do_expression, $.wildcard),

    _named: $ => choice(
      $.identifier,
      alias('for', $.identifier),
      alias('var', $.identifier),
      alias('try', $.identifier),
      $.qualified_identifier,
      $.constructor,
      $.qualified_constructor,
      $.escaped_identifier,
      $.integer,
      $.float,
      $.char,
      $.string,
      $.quasi_quote,
      $.splice,
      $.quotation,
      $.type_quotation,
      $.name_quote,
      $.unit,
      $.tuple_constructor,
      $.parenthesized_operator,
      $.parenthesized_expression,
      $.tuple_expression,
      $.typed_expression,
      $.list_expression,
      $.range_expression,
      $.list_comprehension,
      $.record_update,
      $.block,
      $.match_expression,
    ),

    unit: _ => seq('(', ')'),

    tuple_constructor: _ => seq('(', repeat1(','), ')'),

    parenthesized_operator: $ => seq('(', $._operator_name, ')'),

    parenthesized_expression: $ => seq('(', $._expression, ')'),

    tuple_expression: $ => seq('(', $._expression, repeat1(seq(',', $._expression)), ')'),

    typed_expression: $ => seq('(', $._expression, ':', field('type', $._type), ')'),

    list_expression: $ => seq('[', commaSep(choice($._expression, $.spread_element)), ']'),

    spread_element: $ => seq('...', $._expression),

    range_expression: $ => seq(
      '[',
      field('from', $._expression),
      optional(seq(',', field('next', $._expression))),
      '..',
      optional(field('to', $._expression)),
      ']',
    ),

    list_comprehension: $ => seq(
      '[',
      field('element', $._expression),
      '|',
      commaSep1($._qualifier_item),
      ']',
    ),

    record_update: $ => seq(
      '{',
      '...',
      field('record', $._expression),
      repeat(seq(',', $.field_assignment)),
      optional(','),
      '}',
    ),

    match_expression: $ => seq(
      'match',
      optional(field('value', $.match_subjects)),
      field('body', $.match_body),
    ),

    match_subjects: $ => seq('(', commaSep($._expression), ')'),

    match_body: $ => seq(
      '{',
      repeat(';'),
      optional(seq(
        $.match_arm,
        repeat(seq($._terminator, $.match_arm)),
        optional($._terminator),
      )),
      '}',
    ),

    match_arm: $ => seq(
      sep1(field('pattern', $._pattern)),
      choice(
        seq('->', field('value', $._branch)),
        repeat1($.guard),
      ),
    ),

    guard: $ => seq(
      '|',
      sep1($._qualifier_item),
      '->',
      field('value', $._branch),
    ),

    // Template Haskell
    splice: $ => seq('$', token.immediate('('), $._expression, ')'),

    quotation: $ => seq('[|', $._expression, '|]'),

    type_quotation: $ => seq('[t|', $._type, '|]'),

    quasi_quote: $ => seq($.quasi_quote_start, optional($.quasi_quote_body), '|]'),

    name_quote: $ => seq(
      choice("'", "''"),
      choice(
        $.identifier,
        $.qualified_identifier,
        $.constructor,
        $.qualified_constructor,
        $.escaped_identifier,
        $.parenthesized_operator,
      ),
    ),

    // ---------------------------------------------------------------------
    // Patterns

    _pattern: $ => choice($.infix_pattern, $._cpattern),

    infix_pattern: $ => seq(
      $._cpattern,
      repeat1(seq(field('operator', $._constructor_operator), $._cpattern)),
    ),

    _cpattern: $ => choice(
      $.negative_literal,
      $.constructor_pattern,
      $.record_pattern,
      $._apattern,
    ),

    negative_literal: $ => seq('-', choice($.integer, $.float)),

    constructor_pattern: $ => seq(
      field('constructor', choice($.constructor, $.qualified_constructor)),
      field('arguments', $.pattern_arguments),
    ),

    pattern_arguments: $ => seq('(', commaSep($._pattern), ')'),

    record_pattern: $ => seq(
      field('constructor', choice($.constructor, $.qualified_constructor)),
      '{',
      commaSep($.field_pattern),
      '}',
    ),

    field_pattern: $ => seq(
      field('field', choice(alias($.identifier, $.field_identifier), $.qualified_identifier)),
      optional(seq('=', field('pattern', $._pattern))),
    ),

    _apattern: $ => choice(
      $.identifier,
      $.as_pattern,
      $.wildcard,
      $.constructor,
      $.qualified_constructor,
      $.escaped_identifier,
      $.integer,
      $.float,
      $.char,
      $.string,
      $.quasi_quote,
      $.list_pattern,
      $.unit_pattern,
      $.parenthesized_pattern,
      $.tuple_pattern,
      $.typed_pattern,
      $.bang_pattern,
    ),

    as_pattern: $ => seq(
      field('name', $.identifier),
      token.immediate('@'),
      field('pattern', $._cpattern),
    ),

    list_pattern: $ => seq('[', commaSep(choice($._pattern, $.spread_pattern)), ']'),

    spread_pattern: $ => seq('...', $._pattern),

    unit_pattern: _ => seq('(', ')'),

    parenthesized_pattern: $ => seq('(', $._pattern, ')'),

    tuple_pattern: $ => seq('(', $._pattern, repeat1(seq(',', $._pattern)), ')'),

    typed_pattern: $ => seq('(', $._pattern, ':', field('type', $._type), ')'),

    bang_pattern: $ => seq('!', $._apattern),

    // ---------------------------------------------------------------------
    // Strings

    string: $ => seq(
      $._string_start,
      repeat(choice($.string_content, $.escape_sequence, $.interpolation, $.show_interpolation)),
      $._string_end,
    ),

    // `${e}` puts a string in, `#{e}` the text `show(e)`.
    interpolation: $ => seq(alias($._interpolation_start, '${'), $._expression, '}'),

    show_interpolation: $ => seq(alias($._show_interpolation_start, '#{'), $._expression, '}'),

    // ---------------------------------------------------------------------
    // Names, operators and literals

    identifier: _ => VAR_ID,

    constructor: $ => $._con_id,

    _con_id: _ => token(CON_ID),

    // `Data.Map.` in front of a name; the name follows without a space.
    _qualifier: _ => token(new RegExp(`([${UPPER}]${REST}\\.)+`, 'u')),

    _immediate_var_id: _ => token.immediate(VAR_ID),

    _immediate_con_id: _ => token.immediate(CON_ID),

    // Behind a qualifier slashes are an operator, not a comment: `A.//`.
    _immediate_operator: _ => token.immediate(prec(2, OPERATOR)),

    qualified_identifier: $ => seq(
      alias($._qualifier, $.module),
      alias($._immediate_var_id, $.identifier),
    ),

    qualified_constructor: $ => seq(
      alias($._qualifier, $.module),
      alias($._immediate_con_id, $.constructor),
    ),

    qualified_operator: $ => seq(
      alias($._qualifier, $.module),
      alias($._immediate_operator, $.operator),
    ),

    wildcard: _ => '_',

    // A name between backticks: a Haskell name that is a keyword of curly.
    escaped_identifier: _ => token(new RegExp(`\`[^\`\\s]*[^\`\\s${SYM}]\``, 'u')),

    escaped_operator: _ => token(new RegExp(`\`[^\`\\s]*[${SYM}]\``, 'u')),

    operator: _ => token(OPERATOR),

    // Operators that start with a colon are constructors.
    constructor_operator: _ => token(prec(1, new RegExp(`:[${SYM}]+`, 'u'))),

    _constructor_operator: $ => choice($.constructor_operator, $.qualified_operator, $.escaped_operator),

    _operator: $ => choice(
      $.operator,
      $.constructor_operator,
      $.qualified_operator,
      $.escaped_operator,
    ),

    // An operator where it is a name: in parentheses or in a fixity declaration.
    _operator_name: $ => choice(
      $._operator,
      alias(choice('-', '!', '$'), $.operator),
    ),

    integer: _ => token(choice(
      /0[xX]_*[0-9a-fA-F][0-9a-fA-F_]*/,
      /0[oO]_*[0-7][0-7_]*/,
      /0[bB]_*[01][01_]*/,
      /[0-9][0-9_]*/,
    )),

    float: _ => token(choice(
      /[0-9][0-9_]*\.[0-9][0-9_]*([eE][+-]?[0-9][0-9_]*)?/,
      /[0-9][0-9_]*[eE][+-]?[0-9][0-9_]*/,
      /0[xX]_*[0-9a-fA-F][0-9a-fA-F_]*(\.[0-9a-fA-F][0-9a-fA-F_]*)?[pP][+-]?[0-9][0-9_]*/,
    )),

    char: _ => token(choice(
      /'[^'\\\n]'/,
      /'\\\^.'/,
      /'\\[^\n^][a-zA-Z0-9]{0,8}'/,
    )),

    // ---------------------------------------------------------------------
    // Comments

    // Two or more slashes start a comment, exactly three a documentation
    // comment.  `/* */` comments nest and are read by the scanner.
    line_comment: _ => token(prec(1, choice(
      /\/\/([^\/\n][^\n]*)?/,
      /\/\/\/\/[^\n]*/,
    ))),

    doc_comment: _ => token(prec(1, /\/\/\/([^\/\n][^\n]*)?/)),
  },
});
