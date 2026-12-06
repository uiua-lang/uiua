//! Compiler diagnostics and validation

use super::*;

impl Compiler {
    /// Set whether to print diagnostics as they are encountered
    ///
    /// If this is set to false, diagnostics will be accumulated and can be retrieved with [`Compiler::take_diagnostics`]
    ///
    /// Defaults to false
    pub fn print_diagnostics(&mut self, print_diagnostics: bool) -> &mut Self {
        self.print_diagnostics = print_diagnostics;
        self
    }
    pub(super) fn long_line_diagnostics(&mut self, input: &str, src: &InputSrc) {
        use uiua_parser::{AsciiToken::*, Token::*};
        const STYLE_MAX_WIDTH: usize = 40;
        const ADVICE_MAX_WIDTH: usize = 60;
        const WARNING_MAX_WIDTH: usize = 80;

        if !matches!(src, InputSrc::Macro(_)) {
            let (tokens, _, _) = uiua_parser::lex(input, src.clone(), &mut self.asm.inputs);
            for line in tokens.split(|t| matches!(t.value, Newline)) {
                let mut heuristic = 0;
                let mut first = None;
                let mut toks = line.iter().peekable();
                let mut array_depth = 0i32;
                let mut underscore = false;
                while let Some(tok) = toks.next() {
                    first = first.or(Some(&tok.span));
                    let start = heuristic;
                    heuristic += match &tok.value {
                        Spaces | Comment => 0,
                        Simple(OpenBracket | OpenCurly) => {
                            array_depth += 1;
                            1
                        }
                        Simple(CloseBracket | CloseCurly) => {
                            array_depth -= 1;
                            0
                        }
                        Simple(CloseParen) => 0,
                        Simple(Underscore) => {
                            underscore = true;
                            0
                        }
                        MultilineString(_) => {
                            while let Some(MultilineString(_)) = toks.peek().map(|t| &t.value) {
                                toks.next();
                            }
                            1
                        }
                        MultilineFormatStr(_) => {
                            while let Some(MultilineFormatStr(_)) = toks.peek().map(|t| &t.value) {
                                toks.next();
                            }
                            1
                        }
                        Number | Str(_) | Char(_) if array_depth > 0 => 0,
                        _ => 1,
                    };
                    if heuristic > start && underscore {
                        underscore = false;
                        heuristic = start;
                    }
                }
                if heuristic <= STYLE_MAX_WIDTH {
                    continue;
                }
                let first = first.unwrap().clone();
                let last = line.last().unwrap().span.clone();
                let span = first.merge(last);
                let (kind, face) = if heuristic > WARNING_MAX_WIDTH {
                    (DiagnosticKind::Warning, '😤')
                } else if heuristic > ADVICE_MAX_WIDTH {
                    (DiagnosticKind::Advice, '😠')
                } else {
                    (DiagnosticKind::Style, '🤨')
                };
                let max = match kind {
                    DiagnosticKind::Style => STYLE_MAX_WIDTH,
                    DiagnosticKind::Advice => ADVICE_MAX_WIDTH,
                    DiagnosticKind::Warning => WARNING_MAX_WIDTH,
                    DiagnosticKind::Info => unreachable!(),
                };
                self.emit_diagnostic(
                    format!(
                        "Split this into multiple lines \
                        (heuristic: {heuristic}/{max}) {face}"
                    ),
                    kind,
                    span,
                );
            }
        }
    }
    /// Validate a `DocCommentSig` against a macro.
    pub(super) fn apply_macro_comment(
        &mut self,
        margs: usize,
        comment_sig: &DocCommentSig,
        name: &str,
        span: &CodeSpan,
    ) {
        let Some(functions) = &comment_sig.functions else {
            return;
        };
        if functions.len() != margs {
            self.emit_diagnostic(
                format!(
                    "{name} comment lists {} function{}, but it takes {margs}",
                    functions.len(),
                    if functions.len() == 1 { "" } else { "s" }
                ),
                DiagnosticKind::Warning,
                span.clone(),
            );
        }
    }
    pub(super) fn handle_primitive_deprecation(&mut self, prim: Primitive, span: &CodeSpan) {
        if let Some(suggestion) = prim.deprecation_suggestion() {
            if !self.deprecated_prim_errors.insert(prim) {
                return;
            }
            let suggestion = if suggestion.is_empty() {
                String::new()
            } else {
                format!(", {suggestion}")
            };
            self.emit_diagnostic(
                format!(
                    "{} is deprecated and will be removed in a future version{}",
                    prim.format(),
                    suggestion
                ),
                DiagnosticKind::Warning,
                span.clone(),
            );
        }
    }
    pub(super) fn handle_primitive_experimental(&mut self, prim: Primitive, span: &CodeSpan) {
        if prim.is_experimental() {
            self.experimental_error_it(span, || prim.format());
        }
    }
    pub(super) fn validate_primitive(&mut self, prim: Primitive, span: &CodeSpan) {
        self.handle_primitive_experimental(prim, span);
        self.handle_primitive_deprecation(prim, span);
    }
    pub(super) fn number_diagnostics(&mut self, text: &str, span: &CodeSpan) {
        if !text.contains(',') {
            return;
        }
        let source = span.as_str(&self.asm.inputs, str::to_owned);
        let (whole, frac) = source.split_once('.').unwrap_or((&source, ""));
        for (part, fractional) in [(whole, false), (frac, true)] {
            if !part.contains(',') {
                continue;
            }
            let mut sections = part.split(',').peekable();
            let mut section_span = span.clone();
            if fractional {
                for c in whole.chars().chain(once('.')) {
                    section_span.start += c;
                }
            }
            while let Some(section) = sections.next() {
                let len = section.chars().count();
                section_span.end = section_span.start;
                for c in section.chars() {
                    section_span.end += c;
                }
                let too_short = if fractional {
                    sections.peek().is_some() && len < 2
                } else {
                    section_span.start != span.start
                        && len < if sections.peek().is_some() { 2 } else { 3 }
                };
                if too_short {
                    self.emit_diagnostic(
                        format!("Number section `{section}` is too short"),
                        DiagnosticKind::Style,
                        section_span,
                    );
                    return;
                }
                section_span.start = section_span.end;
                section_span.start += ',';
            }
        }
    }
    pub(super) fn validate_binding_name(&mut self, name: &str, span: &CodeSpan) {
        if ["\u{200b}", "\u{200c}", "\u{200d}"].contains(&name) {
            self.emit_diagnostic("Maybe don't", DiagnosticKind::Advice, span.clone());
        }
        if name.contains('&') {
            self.add_error(span.clone(), "User-defined names may not contain `&`");
        }
        if name
            .trim_end_matches(['!', '‼', '\'', '′', '″', '‴'])
            .chars()
            .count()
            >= 2
            && name.chars().next().unwrap().is_ascii_lowercase()
        {
            let capitalized: String = (name.chars().next())
                .map(|c| c.to_ascii_uppercase())
                .into_iter()
                .chain(name.chars().skip(1))
                .collect();
            self.emit_diagnostic(
                format!(
                    "Binding names with 2 or more characters should be TitleCase \
                    to avoid collisions with future builtin functions. Use `{}` instead of `{}`.",
                    capitalized, name
                ),
                DiagnosticKind::Warning,
                span.clone(),
            );
        }
    }
    pub(super) fn subscript_experimental(&mut self, prim: Primitive, span: &CodeSpan) {
        self.experimental_error(span, || {
            format!(
                "Subcripted {} is experimental. To use it, \
                add `# Experimental!` to the top of the file.",
                prim.format()
            )
        });
    }
    /// Get all diagnostics
    pub fn diagnostics(&self) -> &BTreeSet<Diagnostic> {
        &self.diagnostics
    }
    /// Get all diagnostics mutably
    pub fn diagnostics_mut(&mut self) -> &mut BTreeSet<Diagnostic> {
        &mut self.diagnostics
    }
    /// Take all diagnostics
    ///
    /// These are only available if `print_diagnostics` is `false`
    pub fn take_diagnostics(&mut self) -> BTreeSet<Diagnostic> {
        take(&mut self.diagnostics)
    }
    /// Construct and add a diagnostic with a custom span
    pub fn emit_diagnostic(
        &mut self,
        message: impl Into<String>,
        kind: DiagnosticKind,
        span: impl Into<Span>,
    ) {
        let inputs = self.asm.inputs.clone();
        self.emit_diagnostic_impl(Diagnostic::new(message.into(), span, kind, inputs));
    }
    #[allow(clippy::print_stdout)]
    pub(super) fn emit_diagnostic_impl(&mut self, diagnostic: Diagnostic) {
        if self.ignore && diagnostic.kind < DiagnosticKind::Warning {
            return;
        }
        if self.print_diagnostics {
            eprintln!("{}", diagnostic.report());
        } else {
            self.diagnostics.insert(diagnostic);
        }
    }
    pub(super) fn add_error(&mut self, span: impl Into<Span>, message: impl ToString) {
        let e = self.error(span, message);
        self.errors.push(e);
    }
    pub(super) fn experimental_error<S>(&mut self, span: &CodeSpan, message: impl FnOnce() -> S)
    where
        S: fmt::Display,
    {
        if !self.allow_experimental() {
            self.scope.experimental_error = true;
            self.add_error(span.clone(), message().to_string());
        }
    }
    pub(super) fn experimental_error_it<S>(&mut self, span: &CodeSpan, thing: impl FnOnce() -> S)
    where
        S: fmt::Display,
    {
        self.experimental_error(span, || {
            format!(
                "{} is experimental. Add `# Experimental!` \
                to the top of the file to use it.",
                thing()
            )
        })
    }
    pub(super) fn experimental_error_them<S>(&mut self, span: &CodeSpan, thing: impl FnOnce() -> S)
    where
        S: fmt::Display,
    {
        self.experimental_error(span, || {
            format!(
                "{} are experimental. Add `# Experimental!` \
                to the top of the file to use them.",
                thing()
            )
        })
    }
    pub(super) fn allow_experimental(&self) -> bool {
        let take = (self.scopes())
            .position(|sc| matches!(sc.kind, ScopeKind::File(_)))
            .map(|i| i + 1)
            .unwrap_or(usize::MAX);
        (self.scopes().take(take)).any(|sc| sc.experimental || sc.experimental_error)
    }
    pub(super) fn error_impl(
        asm: &Assembly,
        span: impl Into<Span>,
        message: impl ToString,
    ) -> UiuaError {
        UiuaErrorKind::Run {
            message: span.into().sp(message.to_string()),
            info: Vec::new(),
            inputs: asm.inputs.clone().into(),
        }
        .into()
    }
    pub(super) fn error(&self, span: impl Into<Span>, message: impl ToString) -> UiuaError {
        Self::error_impl(&self.asm, span.into(), message)
    }
    pub(super) fn error_with_info<S, M>(
        &self,
        span: impl Into<Span>,
        message: impl ToString,
        info: impl IntoIterator<Item = (S, M)>,
    ) -> UiuaError
    where
        S: Into<Span>,
        M: ToString,
    {
        UiuaErrorKind::Run {
            message: span.into().sp(message.to_string()),
            info: info
                .into_iter()
                .map(|(s, m)| s.into().sp(m.to_string()))
                .collect(),
            inputs: self.asm.inputs.clone().into(),
        }
        .into()
    }
    pub(super) fn validate_bind(&mut self, name: &str, bindex: Bind, span: &CodeSpan) {
        // Emit deprecation warning
        if let Some(suggestion) = &self.asm.bindings[bindex.index].meta.deprecation {
            let mut message = format!("{name} is deprecated");
            if !suggestion.is_empty() {
                message.push_str(". ");
                message.push_str(suggestion);
                if message.ends_with(char::is_alphanumeric) {
                    message.push('.');
                }
            }
            self.emit_diagnostic(message, DiagnosticKind::Warning, span.clone());
        }
        // Validate public
        if bindex.public {
            return;
        }
        let get = |scope: &Scope| {
            (scope.names.get_last(name)).or_else(|| scope.names.get_last(name.strip_suffix('!')?))
        };
        if !bindex.public
            && get(&self.scope)
                .filter(|l| l.public || !matches!(self.scope.kind, ScopeKind::AllInModule))
                .or_else(|| self.scopes_to_file().skip(1).find_map(get))
                .is_none_or(|l| l.index != bindex.index)
        {
            self.add_error(span.clone(), format!("`{name}` is private"));
        }
    }
    pub(super) fn ignore_diagnostics<T>(
        &mut self,
        ignore: bool,
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        if !ignore {
            return f(self);
        }
        let ignore = replace(&mut self.ignore, true);
        let res = f(self);
        self.ignore = ignore;
        res
    }
    pub(super) fn suppress_diagnostics<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        let diagnostics = take(&mut self.diagnostics);
        let print_diagnostics = take(&mut self.print_diagnostics);
        let res = f(self);
        self.diagnostics
            .retain(|d| d.kind >= DiagnosticKind::Warning);
        self.diagnostics.extend(diagnostics);
        self.print_diagnostics = print_diagnostics;
        res
    }
}

pub(super) fn single_word_and<'a, I>(words: I, mut f: impl FnMut(&Sp<Word>))
where
    I: IntoIterator<Item = &'a Sp<Word>>,
    I::IntoIter: Clone,
{
    let mut iter = words.into_iter();
    if iter.clone().filter(|w| w.value.is_code()).count() == 1 {
        f(iter.find(|w| w.value.is_code()).unwrap())
    }
}

pub(super) fn arr_is_normal_di(arr: &Arr) -> bool {
    if arr.boxes {
        return false;
    }
    let mut is_di = false;
    single_word_and(
        (arr.lines.iter()).flat_map(|item| item.words_or([].as_slice(), |words| words)),
        |m| {
            if let Word::Modified(m) = &m.value {
                let Modified {
                    modifier, operands, ..
                } = &**m;
                if let Modifier::Primitive(Primitive::Dip) = modifier.value {
                    single_word_and(operands, |f| {
                        is_di = matches!(f.value, Word::Primitive(Primitive::Identity));
                    })
                }
            }
        },
    );
    is_di
}
