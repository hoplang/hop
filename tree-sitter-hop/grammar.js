/// <reference types="tree-sitter-cli/dsl" />

// This grammar deliberately accepts a superset of what the projects own parser
// accepts. Return types may be omitted, blocks may be empty, closing tags need
// not match their opening tag, etc.
//
// One place stays strict, because looseness there creates real ambiguity rather
// than removing work: text tokens are kept out of expression positions.

const PREC = {
  lambda: 0,
  range: 1,
  or: 2,
  and: 3,
  equality: 4,
  relational: 5,
  additive: 6,
  multiplicative: 7,
  unary: 8,
  postfix: 9,
};

module.exports = grammar({
  name: "hop",

  extras: ($) => [/\s/, $.comment],

  word: ($) => $.identifier,

  // Record literals are allowed in `match` and `for` subject position, which
  // the hand-written parser forbids.
  //
  // Letting the GLR parser explore both readings resolves them using the
  // contents of the following block which is strictly more
  // accurate than forbidding the literal outright.
  conflicts: ($) => [[$.record_literal, $._expression]],

  supertypes: ($) => [
    $._declaration,
    $._expression,
    $._type,
    $._pattern,
    $._markup,
    $._markup_child,
    $._attribute,
    $._tag_name,
  ],

  rules: {
    source_file: ($) => repeat($._declaration),

    comment: (_) => token(seq("//", /[^\n]*/)),

    _declaration: ($) =>
      choice(
        $.import_declaration,
        $.record_declaration,
        $.enum_declaration,
        $.page_declaration,
        $.impl_declaration,
        $.function_declaration,
      ),

    import_declaration: ($) => seq("import", field("path", $.module_path)),

    // Path segments may be capitalised: a module may be named `Card`.
    module_path: ($) => sep1(choice($.identifier, $.type_identifier), "::"),

    record_declaration: ($) =>
      seq(
        optional($.visibility_modifier),
        "record",
        field("name", $.type_identifier),
        field("body", $.field_declaration_list),
      ),

    enum_declaration: ($) =>
      seq(
        optional($.visibility_modifier),
        "enum",
        field("name", $.type_identifier),
        field("body", $.enum_variant_list),
      ),

    enum_variant_list: ($) => seq("{", commaSep($.enum_variant), "}"),

    enum_variant: ($) =>
      seq(
        field("name", $.type_identifier),
        optional(field("body", $.field_declaration_list)),
      ),

    page_declaration: ($) =>
      seq(
        optional($.visibility_modifier),
        "page",
        field("name", $.type_identifier),
        optional(field("parameters", $.parameters)),
        field("body", $.declaration_list),
      ),

    declaration_list: ($) => seq("{", repeat($._declaration), "}"),

    impl_declaration: ($) =>
      seq(
        "impl",
        optional(field("type_parameters", $.type_parameters)),
        field("type", $._type),
        field("body", $.declaration_list),
      ),

    function_declaration: ($) =>
      seq(
        optional($.visibility_modifier),
        optional(choice($.mutable_specifier, $.state_modifier, $.test_modifier)),
        "fn",
        // A function with a capitalised name, e.g. `fn Card(...)`, can also be
        // called from markup.
        field("name", choice($.identifier, $.type_identifier)),
        optional(field("type_parameters", $.type_parameters)),
        field("parameters", $.parameters),
        // Permissive: the parser requires a return type.
        optional(seq("->", field("return_type", $._type))),
        optional(field("body", $.block)),
      ),

    type_parameters: ($) =>
      seq("[", commaSep(choice($.type_identifier, $.constrained_type_parameter)), "]"),

    // A type parameter with a bound, e.g. `T: Storable`.
    constrained_type_parameter: ($) =>
      seq(field("name", $.type_identifier), ":", field("bound", $.type_identifier)),

    visibility_modifier: (_) => "pub",

    field_declaration_list: ($) => seq("{", commaSep($.field_declaration), "}"),

    field_declaration: ($) =>
      seq(field("name", $._field_identifier), ":", field("type", $._type)),

    parameters: ($) =>
      seq(
        "(",
        commaSep(choice($.self_parameter, $.parameter, $.rest_parameter)),
        ")",
      ),

    self_parameter: (_) => "self",

    self: (_) => "self",

    parameter: ($) =>
      seq(
        field("name", $.identifier),
        optional("?"),
        ":",
        field("type", $._type),
        optional(seq("=", field("fallback", $._expression))),
      ),

    rest_parameter: ($) =>
      seq("...", field("name", $.identifier), ":", field("row", $._row)),

    _row: ($) => choice($.params_row, $.omit_row, $.type_identifier),

    params_row: ($) =>
      seq(
        "Params",
        "[",
        field("function", choice($.identifier, $.type_identifier)),
        "]",
      ),

    omit_row: ($) =>
      seq(
        "Omit",
        "[",
        field("row", $._row),
        repeat1(seq(",", field("name", $.string_literal))),
        optional(","),
        "]",
      ),

    _type: ($) =>
      choice(
        $.generic_type,
        $.type_identifier,
      ),

    generic_type: ($) =>
      seq(
        field("type", $.type_identifier),
        field("type_arguments", $.type_arguments),
      ),

    // Empty for `Tuple[]`.
    type_arguments: ($) => seq("[", commaSep($._type), "]"),

    // Permissive: the parser requires a trailing expression and allows `let`
    // only before it. Both are optional here so that a block stays parseable
    // while it is being written.
    block: ($) =>
      seq(
        "{",
        repeat(choice($.let_statement, $.expression_statement)),
        optional($._expression),
        "}",
      ),

    expression_statement: ($) => seq($._expression, ";"),

    let_statement: ($) =>
      seq(
        "let",
        field("pattern", $._pattern),
        optional(seq(":", field("type", $._type))),
        "=",
        field("value", $._expression),
        ";",
      ),

    mutable_specifier: (_) => "mut",

    state_modifier: (_) => "state",

    // Marks a function declaration as a test.
    test_modifier: (_) => "test",

    _expression: ($) =>
      choice(
        $.identifier,
        $.self,
        $.type_identifier,
        $.scoped_identifier,
        $.string_literal,
        $.integer_literal,
        $.float_literal,
        $.boolean_literal,
        $.array_literal,
        $.tuple_expression,
        $.record_literal,
        $.parenthesized_expression,
        $.block,
        $.unary_expression,
        $.binary_expression,
        $.range_expression,
        $.field_expression,
        $.call_expression,
        $.macro_invocation,
        $.match_expression,
        $.for_expression,
        $.lambda_expression,
        $._markup,
      ),

    scoped_identifier: ($) =>
      seq(
        field("path", $.type_identifier),
        "::",
        field("name", choice($.type_identifier, $.identifier)),
      ),

    parenthesized_expression: ($) => seq("(", $._expression, ")"),

    // A single element without a trailing comma is a parenthesized
    // expression, not a tuple.
    tuple_expression: ($) =>
      seq(
        "(",
        optional(seq($._expression, ",", commaSep($._expression))),
        ")",
      ),

    array_literal: ($) => seq("[", commaSep($._expression), "]"),

    record_literal: ($) =>
      seq(
        field("name", choice($.type_identifier, $.scoped_identifier)),
        field("body", $.field_initializer_list),
      ),

    field_initializer_list: ($) =>
      seq("{", commaSep(choice($.field_initializer, $.spread_element)), "}"),

    field_initializer: ($) =>
      seq(
        field("field", $._field_identifier),
        optional(seq(":", field("value", $._expression))),
      ),

    spread_element: ($) => seq("...", $._expression),

    unary_expression: ($) =>
      prec(PREC.unary, seq(choice("!", "-"), $._expression)),

    binary_expression: ($) => {
      const table = [
        [PREC.or, "||"],
        [PREC.and, "&&"],
        [PREC.equality, "=="],
        [PREC.equality, "!="],
        [PREC.relational, "<"],
        [PREC.relational, ">"],
        [PREC.relational, "<="],
        [PREC.relational, ">="],
        [PREC.additive, "+"],
        [PREC.additive, "-"],
        [PREC.multiplicative, "*"],
        [PREC.multiplicative, "/"],
        [PREC.multiplicative, "%"],
      ];
      return choice(
        ...table.map(([precedence, operator]) =>
          prec.left(
            precedence,
            seq(
              field("left", $._expression),
              field("operator", operator),
              field("right", $._expression),
            ),
          ),
        ),
      );
    },

    field_expression: ($) =>
      prec.left(
        PREC.postfix,
        seq(
          field("value", $._expression),
          ".",
          field("field", $._field_identifier),
        ),
      ),

    call_expression: ($) =>
      prec.left(
        PREC.postfix,
        seq(field("function", $._expression), field("arguments", $.arguments)),
      ),

    macro_invocation: ($) =>
      seq(
        field("macro", $.identifier),
        "!",
        field("arguments", $.arguments),
      ),

    arguments: ($) =>
      seq(
        "(",
        commaSep(choice($.named_argument, $.spread_argument, $._expression)),
        ")",
      ),

    // A name that is not an identifier, e.g. `"aria-label": x`, is quoted.
    named_argument: ($) =>
      seq(
        field("name", choice($.identifier, $.string_literal)),
        ":",
        field("value", $._expression),
      ),

    spread_argument: ($) => seq("...", field("name", $.identifier)),

    match_expression: ($) =>
      seq("match", field("value", $._expression), field("body", $.match_block)),

    match_block: ($) => seq("{", commaSep($.match_arm), "}"),

    match_arm: ($) =>
      seq(field("pattern", $._pattern), "=>", field("value", $._expression)),

    for_expression: ($) =>
      seq(
        "for",
        field("pattern", $._pattern),
        "in",
        field("value", $._expression),
        optional(seq("key", field("key", $._expression))),
        field("body", $.block),
      ),

    lambda_expression: ($) =>
      prec(
        PREC.lambda,
        seq(
          optional(choice($.mutable_specifier, $.state_modifier)),
          field("parameters", $.lambda_parameters),
          choice(
            seq("->", field("return_type", $._type), field("body", $.block)),
            field("body", $._expression),
          ),
        ),
      ),

    lambda_parameters: ($) =>
      choice("||", seq("|", commaSep($.lambda_parameter), "|")),

    lambda_parameter: ($) =>
      seq(
        field("pattern", $._pattern),
        optional(seq(":", field("type", $._type))),
      ),

    range_expression: ($) =>
      prec.left(
        PREC.range,
        seq($._expression, choice("..", "..="), $._expression),
      ),

    _pattern: ($) =>
      choice(
        $.wildcard_pattern,
        $.identifier,
        $.boolean_literal,
        $.integer_literal,
        $.negative_integer_pattern,
        $.string_literal,
        $.type_identifier,
        $.scoped_identifier,
        $.variant_pattern,
        $.record_pattern,
        $.tuple_pattern,
      ),

    wildcard_pattern: (_) => "_",

    negative_integer_pattern: ($) => seq("-", $.integer_literal),

    // A variant with positional fields, e.g. `Some(p)` or `Shape::Circle(r)`.
    variant_pattern: ($) =>
      seq(
        field("type", choice($.type_identifier, $.scoped_identifier)),
        "(",
        commaSep($._pattern),
        ")",
      ),

    // Permissive: the parser reads a single pattern without a trailing comma
    // as a parenthesized pattern rather than a tuple.
    tuple_pattern: ($) => seq("(", commaSep($._pattern), ")"),

    record_pattern: ($) =>
      seq(
        field("type", choice($.type_identifier, $.scoped_identifier)),
        "{",
        commaSep($.field_pattern),
        "}",
      ),

    field_pattern: ($) =>
      seq(
        field("name", $._field_identifier),
        optional(seq(":", field("pattern", $._pattern))),
      ),

    _markup: ($) => choice($.element, $.fragment),

    // Permissive: the closing tag's name is not required to match the opening
    // tag's. Correlating them would need an external scanner to carry a tag
    // stack, and mismatches are the language server's to report.
    element: ($) =>
      choice(
        seq(
          field("open_tag", $.start_tag),
          repeat($._markup_child),
          field("close_tag", $.end_tag),
        ),
        $.self_closing_tag,
      ),

    start_tag: ($) =>
      seq("<", field("name", $._tag_name), repeat($._attribute), ">"),

    self_closing_tag: ($) =>
      seq("<", field("name", $._tag_name), repeat($._attribute), "/>"),

    end_tag: ($) => seq("</", field("name", $._tag_name), ">"),

    fragment: ($) =>
      seq($.fragment_start, repeat($._markup_child), $.fragment_end),

    fragment_start: (_) => seq("<", ">"),
    fragment_end: (_) => seq("</", ">"),

    // A capitalised tag names a function, and is highlighted like a call to
    // one rather than like a type.
    _tag_name: ($) =>
      choice($.tag_name, alias($.type_identifier, $.function_name)),

    _markup_child: ($) =>
      choice(
        $.text,
        alias($.block, $.interpolation),
        $._markup,
        $.markup_comment,
      ),

    _attribute: ($) => choice($.attribute, $.spread_attribute),

    attribute: ($) =>
      seq(
        field("name", $.attribute_name),
        optional(
          seq(
            "=",
            field(
              "value",
              choice($.string_literal, alias($.block, $.interpolation)),
            ),
          ),
        ),
      ),

    spread_attribute: ($) => seq("...", field("name", $.identifier)),

    // Text may contain `>`, `}` and slashes, including a leading `//`: hop has
    // no comments in text position, so `text` takes lexical precedence over
    // the `comment` extra. Text is only valid between markup children, so
    // comments elsewhere are unaffected. Whitespace around text is part of it.
    text: (_) => token(prec(1, /[^<{]+/)),

    markup_comment: (_) =>
      token(seq("<!--", repeat(choice(/[^-]/, /-[^-]/, /--[^>]/)), "-->")),

    tag_name: (_) => /[a-z][a-zA-Z0-9\-_.]*/,

    attribute_name: (_) => /[a-zA-Z_][a-zA-Z0-9\-_.:]*/,

    identifier: (_) => /[a-z_][a-zA-Z0-9_]*/,

    // An identifier that names a record field, wherever fields are named.
    _field_identifier: ($) => alias($.identifier, $.field_identifier),

    type_identifier: (_) => /[A-Z][a-zA-Z0-9_]*/,

    boolean_literal: (_) => choice("true", "false"),

    integer_literal: (_) => /\d+/,

    float_literal: (_) => /\d+\.\d+/,

    string_literal: ($) =>
      seq('"', repeat(choice($.escape_sequence, $.string_content)), '"'),

    string_content: (_) => token.immediate(/[^"\\]+/),

    escape_sequence: (_) => token.immediate(seq("\\", /./)),
  },
});

function commaSep1(rule) {
  return seq(rule, repeat(seq(",", rule)), optional(","));
}

function commaSep(rule) {
  return optional(commaSep1(rule));
}

function sep1(rule, separator) {
  return seq(rule, repeat(seq(separator, rule)));
}
