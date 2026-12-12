; Highlighting queries for hop, in Helix's capture vocabulary.

(identifier) @variable
(self) @variable.builtin
(self_parameter) @variable.builtin
(type_identifier) @type

((type_identifier) @type.builtin
  (#any-of? @type.builtin "Int" "String" "Bool" "Float" "Html" "Array" "Option" "Tuple" "Fn" "StateFn" "MutFn"))

(_expression/type_identifier) @constructor
(_pattern/type_identifier) @constructor
(scoped_identifier name: (type_identifier) @constructor)
(enum_variant name: (type_identifier) @constructor)

((type_identifier) @constant.builtin
  (#any-of? @constant.builtin "Some" "None"))

(field_identifier) @variable.other.member

(parameter name: (identifier) @variable.parameter)
(rest_parameter name: (identifier) @variable.parameter)
(lambda_parameter pattern: (identifier) @variable.parameter)
(named_argument name: (identifier) @variable.parameter)

(function_declaration name: (identifier) @function)
(function_declaration name: (type_identifier) @constructor)

(call_expression function: (identifier) @function)
(call_expression
  function: (scoped_identifier name: (identifier) @function))
(call_expression
  function: (field_expression field: (field_identifier) @function.method))

(macro_invocation macro: (identifier) @function.macro)

(string_literal) @string
(named_argument name: (string_literal) @variable.parameter)
(escape_sequence) @constant.character.escape
(integer_literal) @constant.numeric.integer
(float_literal) @constant.numeric.float
(boolean_literal) @constant.builtin.boolean
(wildcard_pattern) @variable.builtin

(tag_name) @tag

(function_name) @constructor

(attribute "=" @punctuation.delimiter)

(start_tag ["<" ">"] @punctuation.bracket)
(self_closing_tag ["<" "/>"] @punctuation.bracket)
(end_tag ["</" ">"] @punctuation.bracket)
(fragment_start ["<" ">"] @punctuation.bracket)
(fragment_end ["</" ">"] @punctuation.bracket)

(attribute_name) @attribute

[
  "=="
  "!="
  "<="
  ">="
  "&&"
  "||"
  "+"
  "-"
  "*"
  "/"
  "%"
  "!"
  "="
  ".."
  "..="
  "..."
] @operator

; `<` and `>` are operators only inside a binary expression.
(binary_expression operator: ["<" ">"] @operator)

[
  "->"
  "=>"
] @punctuation.delimiter

[
  ","
  ";"
  ":"
  "::"
  "."
  "?"
] @punctuation.delimiter

[
  "("
  ")"
  "["
  "]"
  "{"
  "}"
] @punctuation.bracket

(lambda_parameters ["|" "||"] @punctuation.bracket)

[
  "import"
  "record"
  "enum"
  "page"
  "impl"
  "fn"
  "let"
] @keyword

(visibility_modifier) @keyword.storage.modifier
(mutable_specifier) @keyword.storage.modifier
(state_modifier) @keyword.storage.modifier
(test_modifier) @keyword.storage.modifier

[
  "Params"
  "Omit"
] @type.builtin

"match" @keyword.control.conditional
"for" @keyword.control.repeat
"in" @keyword.control.repeat
"key" @keyword.control.repeat

(comment) @comment
(markup_comment) @comment
