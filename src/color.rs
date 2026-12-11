//! Semantic colors for Uiua source code

use std::{borrow::Cow, fmt};

use colored::Colorize;
use uiua_parser::parse::ident_modifier_args;

use crate::{
    AsciiToken, CodeSpan, Compiler, PrimClass, Primitive, SpanKind, Spans, SubscriptToken, Token,
    lex, lsp::BindingDocsKind,
};

/// A semantic source color, independent of the display's color scheme
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
pub enum Color {
    /// Uncolored text
    #[default]
    Default,
    /// Noadic functions
    Noadic,
    /// Monadic functions
    Monadic,
    /// Dyadic functions
    Dyadic,
    /// Triadic functions
    Triadic,
    /// Tetradic functions
    Tetradic,
    /// Pentadic fucntions
    Pentadic,
    /// Hexadic functions
    Hexadic,
    /// Monadic modifiers
    MonadicMod,
    /// Dyadic modifiers
    DyadicMod,
    /// Triadic modifiers
    TriadicMod,
    /// Modules
    Module,
    /// Numbers
    Number,
    /// String literals, character literals, and format strings
    String,
    /// All kinds of comments
    Comment,
    /// Strand separators
    Strand,
    /// Invalid bindings
    Error,
}

impl Color {
    /// Get this color's RGB value for the terminal's theme, defaulting to dark
    pub fn rgb(self) -> [u8; 3] {
        #[cfg(feature = "terminal-light")]
        {
            static IS_LIGHT: std::sync::LazyLock<bool> =
                std::sync::LazyLock::new(|| terminal_light::luma().is_ok_and(|luma| luma > 0.6));
            if *IS_LIGHT {
                return self.rgb_light();
            }
        }
        self.rgb_dark()
    }
    /// Get this color's RGB value in the pad's dark theme
    pub const fn rgb_dark(self) -> [u8; 3] {
        match self {
            Self::Default => [0xd1, 0xda, 0xec],
            Self::Noadic => [0xed, 0x5e, 0x6a],
            Self::Monadic => [0x95, 0xd1, 0x6a],
            Self::Dyadic => [0x54, 0xb0, 0xfc],
            Self::Triadic => [0x80, 0x78, 0xf1],
            Self::Tetradic => [0xf5, 0x90, 0xc8],
            Self::Pentadic => [0xf8, 0x70, 0xa0],
            Self::Hexadic => [0xff, 0x50, 0x80],
            Self::MonadicMod => [0xf0, 0xc3, 0x6f],
            Self::DyadicMod => [0xcc, 0x6b, 0xe9],
            Self::TriadicMod => [0x40, 0xf0, 0xa0],
            Self::Module => [0xd7, 0xbe, 0x8c],
            Self::Number => [0xf0, 0x80, 0x50],
            Self::String => [0x20, 0xf9, 0xfc],
            Self::Comment => [0x88, 0x88, 0x88],
            Self::Strand => [0x96, 0x9d, 0xa3],
            Self::Error => [0xff, 0x44, 0x44],
        }
    }
    /// Get this color's RGB value in the pad's light theme
    pub const fn rgb_light(self) -> [u8; 3] {
        match self {
            Self::Default => [0x33, 0x44, 0x44],
            Self::String => [0x11, 0xcc, 0x99],
            Self::Strand => [0x72, 0x73, 0x73],
            _ => self.rgb_dark(),
        }
    }
    /// Get a primitive's semantic color, accounting for its subscript
    pub fn primitive(prim: Primitive, sub: Option<&SubscriptToken>) -> Self {
        match prim.class() {
            PrimClass::Arguments | PrimClass::Debug if prim.modifier_args().is_none() => {
                Self::Default
            }
            PrimClass::Constant => Self::Number,
            _ => {
                if let Some(margs) = prim.modifier_args() {
                    Self::modifier(margs)
                } else {
                    prim.subscript_sig(sub)
                        .map(|sig| sig.args())
                        .or(prim.args())
                        .map(Self::function)
                        .unwrap_or_default()
                }
            }
        }
    }
    fn function(args: usize) -> Self {
        match args {
            0 => Self::Noadic,
            1 => Self::Monadic,
            2 => Self::Dyadic,
            3 => Self::Triadic,
            4 => Self::Tetradic,
            5 => Self::Pentadic,
            _ => Self::Hexadic,
        }
    }
    fn modifier(args: usize) -> Self {
        match args {
            0 => Self::Default,
            1 => Self::MonadicMod,
            2 => Self::DyadicMod,
            _ => Self::TriadicMod,
        }
    }
    fn span(kind: SpanKind) -> Self {
        match kind {
            SpanKind::Primitive(prim, sub) | SpanKind::Subscript(Some(prim), sub) => {
                Self::primitive(prim, sub.as_ref())
            }
            SpanKind::Ident {
                docs: Some(docs), ..
            } => match docs.kind {
                BindingDocsKind::Function { sig, .. } => Self::function(sig.args()),
                BindingDocsKind::Modifier(margs) => Self::modifier(margs),
                BindingDocsKind::Module { .. } => Self::Module,
                BindingDocsKind::Error => Self::Error,
                BindingDocsKind::Constant(_) => Self::Default,
            },
            SpanKind::PrimArgs(_) => Self::Module,
            SpanKind::String | SpanKind::ImportSrc(_) => Self::String,
            SpanKind::Number | SpanKind::Subscript(None, _) => Self::Number,
            SpanKind::Comment | SpanKind::OutputComment | SpanKind::TypeSigComment => Self::Comment,
            SpanKind::Strand => Self::Strand,
            SpanKind::MacroDelim(margs) => Self::modifier(margs),
            SpanKind::Obverse(_) => Self::primitive(Primitive::Obverse, None),
            _ => Self::Default,
        }
    }
    /// Color a string for use in the terminal
    pub fn on_terminal<T: AsRef<str>>(self, text: T) -> TerminalText<T> {
        if let Color::Default = self {
            return TerminalText { text, color: None };
        }
        let [r, g, b] = self.rgb();
        TerminalText {
            text,
            color: Some(colored::Color::TrueColor { r, g, b }),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
/// Colored text ready to be written to the terminal
#[allow(missing_docs)]
pub struct TerminalText<T> {
    pub text: T,
    pub color: Option<colored::Color>,
}

impl<T: AsRef<str>> fmt::Display for TerminalText<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if let Some(color) = self.color {
            write!(f, "{}", self.text.as_ref().color(color))
        } else {
            write!(f, "{}", self.text.as_ref())
        }
    }
}

/// Split Uiua source into text and semantic colors
///
/// Concatenating the returned text reproduces the source, including whitespace.
///
/// The code will be compiled so that functions can be given the correct colors.
/// For a non-compiling version that can't color identifiers, see [`color_tokens`].
pub fn color_compiled(code: &str) -> Vec<(Cow<'_, str>, Color)> {
    tokens_from_spans(code, Spans::from_input(code))
}

/// Split Uiua source into text and semantic colors
///
/// Concatenating the returned text reproduces the source, including whitespace.
///
/// The code will be tokenized but not compiled, so identifiers will not be colored.
/// For a compiling version that colors identifiers, see [`color_compiled`].
pub fn color_tokens(code: &str) -> Vec<(Cow<'_, str>, Color)> {
    fn primitive(token: &Token) -> Option<Primitive> {
        match token {
            Token::Glyph(prim) => Some(*prim),
            Token::PrimExclam(prim) if prim.glyph().is_none() => Some(*prim),
            Token::Simple(ascii) => Primitive::from_ascii(*ascii),
            _ => None,
        }
    }

    let (tokens, ..) = lex(code, (), &mut Default::default());
    let colors = tokens.iter().enumerate().map(|(i, token)| {
        let color = if let Some(prim) = primitive(&token.value) {
            let sub = tokens.get(i + 1).and_then(|next| match &next.value {
                Token::Subscr(sub) => Some(sub),
                _ => None,
            });
            Color::primitive(prim, sub)
        } else {
            match &token.value {
                Token::Ident(ident) => Color::modifier(ident_modifier_args(ident)),
                Token::Number | Token::BasedInt(_) => Color::Number,
                Token::Char(_)
                | Token::Str(_)
                | Token::FormatStr(_)
                | Token::MultilineString(_)
                | Token::MultilineFormatStr(_) => Color::String,
                Token::Comment
                | Token::SemanticComment(_)
                | Token::TypeSigComment
                | Token::OutputComment(_) => Color::Comment,
                Token::Simple(AsciiToken::Underscore) => Color::Strand,
                Token::PrimExclam(_) => Color::Module,
                Token::Subscr(sub) => i
                    .checked_sub(1)
                    .and_then(|i| primitive(&tokens[i].value))
                    .map(|prim| Color::primitive(prim, Some(sub)))
                    .unwrap_or(Color::Number),
                _ => Color::Default,
            }
        };
        (token.span.clone(), color)
    });
    tokens_from_colors(code, colors)
}

/// Split Uiua source into colors using an existing compiler's binding information
pub fn color_tokens_with_compiler<'a>(
    code: &'a str,
    compiler: &Compiler,
) -> Vec<(Cow<'a, str>, Color)> {
    tokens_from_spans(code, Spans::with_compiler(code, compiler))
}

fn tokens_from_spans(code: &str, spans: Spans) -> Vec<(Cow<'_, str>, Color)> {
    tokens_from_colors(
        code,
        spans
            .spans
            .into_iter()
            .map(|span| (span.span, Color::span(span.value))),
    )
}

fn tokens_from_colors(
    code: &str,
    colors: impl IntoIterator<Item = (CodeSpan, Color)>,
) -> Vec<(Cow<'_, str>, Color)> {
    let mut tokens = Vec::new();
    let mut end = 0;
    for (span, color) in colors {
        let start = (span.start.byte_pos as usize).max(end);
        let span_end = span.end.byte_pos as usize;
        if span_end <= start {
            continue;
        }
        if end < start {
            tokens.push((Cow::Borrowed(&code[end..start]), Color::Default));
        }
        end = span_end;
        tokens.push((Cow::Borrowed(&code[start..end]), color));
    }
    if end < code.len() {
        tokens.push((Cow::Borrowed(&code[end..]), Color::Default));
    }
    tokens
}
