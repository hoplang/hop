use std::fmt;

use crate::document::{CheapString, DocumentRange};
use crate::hop::uncooked_string::UncookedString;

#[derive(Clone, Copy)]
pub enum LangTokenPair {
    Parens,
    Brackets,
    Braces,
}

impl LangToken {
    pub fn identifier(self) -> Option<CheapString> {
        match self {
            LangToken::Identifier(name) => Some(name),
            _ => None,
        }
    }

    /// An identifier that starts with an ASCII uppercase character.
    pub fn uppercase_identifier(self) -> Option<CheapString> {
        self.identifier()
            .filter(|name| name.as_str().starts_with(|c: char| c.is_ascii_uppercase()))
    }

    /// An identifier that does not start with an ASCII uppercase character.
    pub fn not_uppercase_identifier(self) -> Option<CheapString> {
        self.identifier()
            .filter(|name| !name.as_str().starts_with(|c: char| c.is_ascii_uppercase()))
    }
}

impl LangTokenPair {
    pub fn left_delimiter(&self) -> LangToken {
        match self {
            LangTokenPair::Braces => LangToken::LeftBrace,
            LangTokenPair::Parens => LangToken::LeftParen,
            LangTokenPair::Brackets => LangToken::LeftBracket,
        }
    }
    pub fn right_delimiter(&self) -> LangToken {
        match self {
            LangTokenPair::Braces => LangToken::RightBrace,
            LangTokenPair::Parens => LangToken::RightParen,
            LangTokenPair::Brackets => LangToken::RightBracket,
        }
    }
}

/// A token in the surface languge, outside of the markup tokenization mode.
#[derive(Debug, Clone, PartialEq)]
pub enum LangToken {
    Identifier(CheapString),
    StringLiteral(UncookedString),
    IntLiteral(CheapString),
    FloatLiteral(f64),
    Underscore,
    Assign,
    Eq,
    NotEq,
    LessThan,
    GreaterThan,
    LessThanOrEqual,
    GreaterThanOrEqual,
    LogicalAnd,
    LogicalOr,
    Pipe,
    Plus,
    Minus,
    Asterisk,
    Slash,
    Percent,
    Not,
    Dot,
    DotDot,
    DotDotDot,
    DotDotEq,
    LeftParen,
    RightParen,
    LeftBracket,
    RightBracket,
    LeftBrace,
    RightBrace,
    Colon,
    ColonColon,
    Question,
    Comma,
    Semicolon,
    Arrow,
    FatArrow,
    // Keywords
    True,
    False,
    In,
    Let,
    Mut,
    Render,
    Import,
    Record,
    Match,
    For,
    Enum,
    Page,
    Fn,
    Impl,
    SelfValue,
    Pub,
    Test,
    Some,
    None,
    // Type tokens
    TypeString,
    TypeInt,
    TypeFloat,
    TypeBool,
    TypeHtml,
    TypeArray,
    TypeOption,
    TypeTuple,
    TypeFn,
    TypeRenderFn,
    TypeMutFn,
}

/// A token in the markup tokenization mode.
#[derive(Debug)]
pub enum MarkupToken {
    /// An HTML comment. E.g.
    /// ```text
    /// <!-- hello -->
    /// ^^^^^^^^^^^^^^
    /// ```
    Comment { range: DocumentRange },
    /// The start of a tag. E.g.
    /// ```text
    /// <div class="foo">
    /// ^^^^
    /// ```
    OpeningTagStart {
        tag_name: DocumentRange,
        range: DocumentRange,
    },
    /// A closing tag, read whole. E.g.
    /// ```text
    /// </div>
    /// ^^^^^^
    /// ```
    ClosingTag {
        tag_name: DocumentRange,
        range: DocumentRange,
    },
    /// The opening tag of a fragment. E.g.
    /// ```text
    /// <>hello</>
    /// ^^
    /// ```
    FragmentStart { range: DocumentRange },
    /// The closing tag of a fragment. E.g.
    /// ```text
    /// <>hello</>
    ///        ^^^
    /// ```
    FragmentEnd { range: DocumentRange },
    /// Static text. E.g.
    /// ```text
    /// <div>hello world</div>
    ///      ^^^^^^^^^^^
    /// ```
    Text { range: DocumentRange },
    /// A newline in text position, kept out of the surrounding Text.
    Newline { range: DocumentRange },
    /// The `{` that opens an expression in text position. E.g.
    /// ```text
    /// <div>{x.to_string()}</div>
    ///      ^
    /// ```
    ExpressionStart { left_brace: DocumentRange },
}

/// A token that follows an MarkupToken::OpeningTagStart token.
pub enum TagToken {
    /// An attribute. E.g.
    /// ```text
    /// <div foo="bar">
    ///      ^^^^^^^^^
    /// ```
    /// The `value` field is `None` for value-less attributes.
    Attribute {
        name: DocumentRange,
        value: Option<AttributeString>,
    },
    /// The start of an expression-valued attribute. E.g.
    /// ```text
    /// <div foo={...}>
    ///      ^^^^^
    /// ```
    AttributeExpressionStart {
        name: DocumentRange,
        left_brace: DocumentRange,
    },
    /// A spread on a tag, e.g.
    /// ```text
    /// <div ...foo>
    ///      ^^^^^^
    /// ```
    Spread {
        name: DocumentRange,
        range: DocumentRange,
    },
    /// A `{` inside a tag. No tag takes one, so this is only ever reported
    /// as an error. E.g.
    /// ```text
    /// <div {x}>
    ///      ^
    /// ```
    ExpressionStart { left_brace: DocumentRange },
    /// The `>` that ends the tag. E.g.
    /// ```text
    /// <div>
    ///     ^
    /// ```
    End { range: DocumentRange },
    /// The `/>` that ends the tag. E.g.
    /// ```text
    /// <br/>
    ///    ^^
    /// ```
    SelfClosingEnd { range: DocumentRange },
}

/// A raw text element's body: everything up to and including its closing tag. E.g.
/// ```text
/// <script>let x = 20;</script>
///         ^^^^^^^^^^^^^^^^^^^^
/// ```
pub struct RawTextToken {
    /// The text between the tags. None when the element was empty.
    /// E.g.
    /// ```text
    /// <script>let x = 20;</script>
    ///         ^^^^^^^^^^^
    /// ```
    pub content: Option<DocumentRange>,
    /// The closing tag, or `None` when the input ended before one was found.
    pub closing_tag: Option<RawTextClosingTag>,
}

/// The closing tag of a raw text element. E.g.
/// ```text
/// <script>let x = 20;</script>
///                    ^^^^^^^^^
/// ```
pub struct RawTextClosingTag {
    /// The name in the closing tag. E.g.
    /// ```text
    /// <script>let x = 20;</script>
    ///                      ^^^^^^
    /// ```
    pub tag_name_range: DocumentRange,
    /// The whole closing tag, from `</` to `>`.
    pub range: DocumentRange,
}

/// A quoted attribute value, which is a string literal.
pub struct AttributeString {
    pub value: UncookedString,
    pub quoted_range: DocumentRange,
}

impl fmt::Display for LangToken {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            LangToken::Identifier(name) => write!(f, "{}", name),
            LangToken::StringLiteral(s) => write!(f, "\"{}\"", s),
            LangToken::IntLiteral(i) => write!(f, "{}", i),
            LangToken::FloatLiteral(float_val) => write!(f, "{}", float_val),
            LangToken::Underscore => write!(f, "_"),
            LangToken::Assign => write!(f, "="),
            LangToken::Eq => write!(f, "=="),
            LangToken::NotEq => write!(f, "!="),
            LangToken::LessThan => write!(f, "<"),
            LangToken::GreaterThan => write!(f, ">"),
            LangToken::LessThanOrEqual => write!(f, "<="),
            LangToken::GreaterThanOrEqual => write!(f, ">="),
            LangToken::LogicalAnd => write!(f, "&&"),
            LangToken::LogicalOr => write!(f, "||"),
            LangToken::Pipe => write!(f, "|"),
            LangToken::Plus => write!(f, "+"),
            LangToken::Minus => write!(f, "-"),
            LangToken::Asterisk => write!(f, "*"),
            LangToken::Slash => write!(f, "/"),
            LangToken::Percent => write!(f, "%"),
            LangToken::Not => write!(f, "!"),
            LangToken::Dot => write!(f, "."),
            LangToken::DotDot => write!(f, ".."),
            LangToken::DotDotDot => write!(f, "..."),
            LangToken::DotDotEq => write!(f, "..="),
            LangToken::LeftParen => write!(f, "("),
            LangToken::RightParen => write!(f, ")"),
            LangToken::LeftBracket => write!(f, "["),
            LangToken::RightBracket => write!(f, "]"),
            LangToken::LeftBrace => write!(f, "{{"),
            LangToken::RightBrace => write!(f, "}}"),
            LangToken::Colon => write!(f, ":"),
            LangToken::ColonColon => write!(f, "::"),
            LangToken::Question => write!(f, "?"),
            LangToken::Comma => write!(f, ","),
            LangToken::Semicolon => write!(f, ";"),
            LangToken::Arrow => write!(f, "->"),
            LangToken::FatArrow => write!(f, "=>"),
            LangToken::In => write!(f, "in"),
            LangToken::Let => write!(f, "let"),
            LangToken::Mut => write!(f, "mut"),
            LangToken::Render => write!(f, "render"),
            LangToken::True => write!(f, "true"),
            LangToken::False => write!(f, "false"),
            LangToken::Import => write!(f, "import"),
            LangToken::Record => write!(f, "record"),
            LangToken::Match => write!(f, "match"),
            LangToken::For => write!(f, "for"),
            LangToken::Enum => write!(f, "enum"),
            LangToken::Page => write!(f, "page"),
            LangToken::Fn => write!(f, "fn"),
            LangToken::Impl => write!(f, "impl"),
            LangToken::SelfValue => write!(f, "self"),
            LangToken::Pub => write!(f, "pub"),
            LangToken::Test => write!(f, "test"),
            LangToken::Some => write!(f, "Some"),
            LangToken::None => write!(f, "None"),
            LangToken::TypeString => write!(f, "String"),
            LangToken::TypeInt => write!(f, "Int"),
            LangToken::TypeFloat => write!(f, "Float"),
            LangToken::TypeBool => write!(f, "Bool"),
            LangToken::TypeHtml => write!(f, "Html"),
            LangToken::TypeArray => write!(f, "Array"),
            LangToken::TypeOption => write!(f, "Option"),
            LangToken::TypeTuple => write!(f, "Tuple"),
            LangToken::TypeFn => write!(f, "Fn"),
            LangToken::TypeRenderFn => write!(f, "RenderFn"),
            LangToken::TypeMutFn => write!(f, "MutFn"),
        }
    }
}
