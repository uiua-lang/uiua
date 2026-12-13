//! Compiler code for modifiers
#![allow(clippy::redundant_closure_call)]

use super::*;
use algebra::{derivative, integral};
use invert::InversionError;
use pre_eval::PreEvalMode;

use crate::{SubNumOrVar, algorithm::map::MapParam, grid_fmt::GridFmt};

const MAX_COMPTIME_DEPTH: usize = if cfg!(debug_assertions) { 5 } else { 20 };

macro_rules! func {
    ($expr:expr) => {
        (|| -> UiuaResult<_> { Ok($expr) })()?
    };
}

#[derive(Debug, Clone)]
pub struct OptionalArg {
    pub name: &'static str,
    pub comment: &'static str,
    pub default: Value,
}

impl Compiler {
    fn desugar_function_pack(
        &mut self,
        modifier: &Sp<Modifier>,
        operand: &Sp<Word>,
        subscript: Option<Sp<Subscript>>,
    ) -> UiuaResult<Option<Node>> {
        let Sp {
            value: Word::Pack(pack),
            span,
        } = operand
        else {
            return Ok(None);
        };
        if let Some(down_span) = &pack.down_span {
            self.experimental_error(down_span, || {
                "Lexical ordering is experimental. To use it, \
                add `# Experimental!` to the top of the file."
            });
        }
        let mut node = match &modifier.value {
            Modifier::Macro(..) => {
                let new = Modified {
                    modifier: modifier.clone(),
                    operands: (pack.lexical_order())
                        .map(|b| b.clone().map(Word::Func))
                        .collect(),
                    pack_expansion: true,
                };
                self.modified(new, subscript)
            }
            Modifier::Primitive(Primitive::Dip) => {
                let mut nodes = Vec::with_capacity(pack.branches.len());
                let mut errors = Vec::new();
                for br in pack.lexical_order().cloned() {
                    match self.func(br.value, br.span.clone()) {
                        Ok(node) => {
                            let sig = self.sig_of(&node, &br.span)?;
                            nodes.push(SigNode::new(sig, node));
                        }
                        Err(e) => errors.push(e),
                    }
                }
                if !errors.is_empty() {
                    return Err(UiuaError::from_multi(errors));
                }
                let mut nodes = nodes.into_iter().rev();
                let dip_span = self.add_span(modifier.span.clone());
                let mut res = nodes.next().unwrap().node;
                for node in nodes {
                    res = Node::from_iter([
                        Node::Mod(Primitive::Dip, eco_vec![res.sig_node().unwrap()], dip_span),
                        node.node,
                    ]);
                }
                Ok(res)
            }
            Modifier::Primitive(Primitive::Rows | Primitive::Inventory) => {
                let mut branches = pack.lexical_order().cloned();
                let mut new = Modified {
                    modifier: modifier.clone(),
                    operands: vec![branches.next().unwrap().map(Word::Func)],
                    pack_expansion: true,
                };
                for branch in branches {
                    let mut func = Func {
                        lines: branch.value.lines,
                        signature: None,
                        closed: true,
                    };
                    if func.word_lines().count() == 0 {
                        func.lines.push(Item::Words(Vec::new()));
                    }
                    (func.word_lines_mut().next().unwrap())
                        .insert(0, span.clone().sp(Word::Modified(Box::new(new))));
                    new = Modified {
                        modifier: modifier.clone(),
                        operands: vec![branch.span.clone().sp(Word::Func(func))],
                        pack_expansion: true,
                    };
                }
                self.modified(new, subscript)
            }
            Modifier::Primitive(Primitive::Try) => self.try_(
                pack.lexical_order()
                    .cloned()
                    .map(|f| f.map(Word::Func))
                    .collect(),
                modifier.span.clone(),
                false,
            ),
            Modifier::Primitive(Primitive::Pattern) => self.try_(
                pack.lexical_order()
                    .cloned()
                    .map(|f| f.map(Word::Func))
                    .collect(),
                modifier.span.clone(),
                true,
            ),
            Modifier::Primitive(Primitive::Fill) => {
                let mut branches = pack.lexical_order().cloned().rev();
                let mut new = Modified {
                    modifier: modifier.clone(),
                    operands: {
                        let mut ops: Vec<_> = branches
                            .by_ref()
                            .take(2)
                            .map(|w| w.map(Word::Func))
                            .collect();
                        ops.reverse();
                        ops
                    },
                    pack_expansion: true,
                };
                for branch in branches {
                    new = Modified {
                        modifier: modifier.clone(),
                        operands: vec![
                            branch.map(Word::Func),
                            span.clone().sp(Word::Modified(Box::new(new))),
                        ],
                        pack_expansion: true,
                    };
                }
                self.modified(new, subscript)
            }
            Modifier::Primitive(Primitive::On) => {
                let mut words = Vec::new();
                let mut branches = pack.lexical_order().cloned();
                if let Some(func) = branches.next() {
                    words.push(func.map(Word::Func));
                }
                for branch in branches {
                    let mut word = Word::Modified(Box::new(Modified {
                        modifier: modifier.clone(),
                        operands: vec![branch.clone().map(Word::Func)],
                        pack_expansion: true,
                    }));
                    if let Some(sub) = &subscript {
                        word = Word::Subscripted(Box::new(Subscripted {
                            script: sub.clone().map(Into::into),
                            word: branch.span.clone().sp(word),
                        }))
                    }
                    words.push(branch.span.sp(word));
                }
                self.words(words)
            }
            Modifier::Primitive(Primitive::Switch) => self.switch(
                (pack.lexical_order().cloned())
                    .map(|sp| sp.map(Word::Func))
                    .collect(),
                modifier.span.clone(),
            ),
            Modifier::Primitive(Primitive::Obverse) => {
                let mut nodes = Vec::new();
                let mut spans = Vec::new();
                for br in pack.lexical_order() {
                    let word = br.clone().map(Word::Func);
                    let span = word.span.clone();
                    let sn = self.word_sig(word)?;
                    nodes.push(sn);
                    spans.push(span);
                }
                let mut cust = CustomInverse {
                    is_obverse: true,
                    ..Default::default()
                };
                match nodes.as_slice() {
                    [a, b] => {
                        cust.normal = Ok(a.clone());
                        if a.sig == b.sig.inverse() {
                            cust.un = Some(b.clone());
                        } else if a.sig.anti().is_some_and(|sig| sig == b.sig) {
                            cust.anti = Some(b.clone());
                        } else {
                            cust.under = Some((a.clone(), b.clone()));
                        }
                    }
                    [a, b, c] => {
                        cust.normal = Ok(a.clone());
                        if !b.node.is_empty() && !c.node.is_empty() {
                            cust.under = Some((b.clone(), c.clone()));
                        }
                    }
                    [a, b, c, d] => {
                        cust.normal = Ok(a.clone());
                        if !b.node.is_empty() {
                            if !a.sig.is_compatible_with(b.sig.inverse()) {
                                self.emit_diagnostic(
                                    format!(
                                        "First and second functions must have \
                                        opposite signatures, \
                                        but their signatures are {} and {}",
                                        a.sig, b.sig
                                    ),
                                    DiagnosticKind::Warning,
                                    modifier.span.clone(),
                                );
                            }
                            cust.un = Some(b.clone());
                        }
                        if !d.node.is_empty() {
                            if !c.node.is_empty() {
                                cust.under = Some((c.clone(), d.clone()));
                            }
                            if a.sig.anti().is_some_and(|sig| sig == d.sig) {
                                cust.anti = Some(d.clone());
                            }
                        }
                    }
                    [a, b, c, d, e] => {
                        cust.normal = Ok(a.clone());
                        if !b.node.is_empty() {
                            if !a.sig.is_compatible_with(b.sig.inverse()) {
                                self.emit_diagnostic(
                                    format!(
                                        "First and second functions must have \
                                        opposite signatures, \
                                        but their signatures are {} and {}",
                                        a.sig, b.sig
                                    ),
                                    DiagnosticKind::Warning,
                                    modifier.span.clone(),
                                );
                            }
                            cust.un = Some(b.clone());
                        }
                        if !c.node.is_empty() && !d.node.is_empty() {
                            cust.under = Some((c.clone(), d.clone()));
                        }
                        if !e.node.is_empty() {
                            match a.sig.anti() {
                                None => self.emit_diagnostic(
                                    format!(
                                        "An anti inverse is specified, but the first \
                                        function's signature {} cannot have an \
                                        anti inverse",
                                        a.sig
                                    ),
                                    DiagnosticKind::Warning,
                                    modifier.span.clone(),
                                ),
                                Some(sig) if sig != e.sig => {
                                    self.emit_diagnostic(
                                        format!(
                                            "The first function's signature implies an \
                                            anti inverse with signature {sig}, but the \
                                            fifth function's signature is {}",
                                            e.sig
                                        ),
                                        DiagnosticKind::Warning,
                                        modifier.span.clone(),
                                    );
                                }
                                Some(_) => {}
                            }
                            cust.anti = Some(e.clone());
                        }
                    }
                    funcs => {
                        return Err(self.error(
                            modifier.span.clone(),
                            format!(
                                "{} requires between 1 and 5 branches, \
                                but {} were provided",
                                Primitive::Obverse.format(),
                                funcs.len()
                            ),
                        ));
                    }
                };
                let set_inverses = SetInverses {
                    un: cust.un.is_some(),
                    anti: cust.anti.is_some(),
                    under: cust.under.is_some(),
                };
                self.code_meta
                    .obverses
                    .insert(modifier.span.clone(), set_inverses);
                for span in spans {
                    if let Some(sig_decl) = self.code_meta.function_sigs.get_mut(&span) {
                        sig_decl.set_inverses = set_inverses;
                    }
                }
                let span = self.add_span(modifier.span.clone());
                Ok(Node::CustomInverse(cust.into(), span))
            }
            Modifier::Primitive(Primitive::Path) if pack.branches.len() == 3 => {
                let mut args = EcoVec::with_capacity(3);
                for branch in pack.lexical_order().cloned() {
                    args.push(self.word_sig(branch.map(Word::Func))?);
                }
                args.make_mut().swap(1, 2);
                let span = self.add_span(modifier.span.clone());
                Ok(Node::ImplMod(ImplPrimitive::Astar, args, span))
            }
            Modifier::Primitive(Primitive::Reduce) => {
                let mut args = EcoVec::new();
                for branch in pack.lexical_order().cloned() {
                    if branch.value.lines.iter().all(|item| {
                        item.words_or(false, |words| words.iter().all(|w| !w.value.is_code()))
                    }) {
                        continue;
                    }
                    let span = branch.span.clone();
                    let f = self.word_sig(branch.map(Word::Func))?;
                    if f.sig != (2, 1) && f.sig != (1, 1) {
                        let message = format!(
                            "{} pack functions must have signature \
                            |2.1 or |1.1, but this has signature {}",
                            Primitive::Reduce.format(),
                            f.sig
                        );
                        self.add_error(span.clone(), message);
                    }
                    args.push((span, f));
                }
                let mut node = Node::empty();
                for (span, f) in args.into_iter().rev() {
                    let spandex = self.add_span(span);
                    if f.sig.args() == 2 {
                        // Reduce
                        if !matches!(node, Node::Mod(Primitive::Rows, ..)) {
                            node = Node::Mod(
                                Primitive::Rows,
                                eco_vec![node.sig_node().unwrap()],
                                spandex,
                            );
                        }
                        node.push(Node::Mod(Primitive::Reduce, eco_vec![f], spandex))
                    } else {
                        // Rows
                        match &mut node {
                            Node::Mod(Primitive::Rows, args, _) => {
                                args.make_mut()[0].node.push(f.node)
                            }
                            node => {
                                node.push(f.node);
                                *node = Node::Mod(
                                    Primitive::Rows,
                                    eco_vec![take(node).sig_node().unwrap()],
                                    spandex,
                                );
                            }
                        }
                    }
                }
                Ok(node)
            }
            Modifier::Primitive(Primitive::Fold) if pack.branches.len() == 2 => {
                self.experimental_error_it(&modifier.span, || {
                    format!("{} function pack", Primitive::Fold.format())
                });
                let mut args = pack.lexical_order().cloned().map(|w| w.map(Word::Func));
                let f = self.word_sig(args.next().unwrap())?;
                let g = self.word_sig(args.next().unwrap())?;
                let args = eco_vec![f, g];
                let span = self.add_span(modifier.span.clone());
                Ok(Node::ImplMod(ImplPrimitive::FoldWhile, args, span))
            }
            m if m.subscript_margs(subscript.as_ref().map(|s| &s.value)) >= 2 => {
                let new = Modified {
                    modifier: modifier.clone(),
                    operands: pack
                        .lexical_order()
                        .cloned()
                        .map(|w| w.map(Word::Func))
                        .collect(),
                    pack_expansion: true,
                };
                self.modified(new, subscript)
            }
            m => {
                if let Modifier::Ref(name) = m {
                    if let Ok(Some((_, bind))) = self.ref_bind(name) {
                        if self.asm.code_macros.contains_key(&bind.index) {
                            return Ok(None);
                        }
                    } else {
                        return Ok(None);
                    }
                }
                return Err(self.error(
                    modifier.span.clone().merge(operand.span.clone()),
                    format!("{m} cannot use a function pack"),
                ));
            }
        }?;
        if let Some(boxes) = pack.is_array {
            let sig = self.sig_of(&node, span)?;
            let span = self.add_span(span.clone());
            if sig.outputs() == 2 && !boxes {
                node.push(Node::Prim(Primitive::Couple, span));
            } else if sig.outputs() != 0 {
                node = Node::Array {
                    len: sig.outputs(),
                    boxed: boxes,
                    inner: node.into(),
                    allow_ext: false,
                    prim: None,
                    span,
                }
            }
        }
        Ok(Some(node))
    }
    pub(crate) fn modified(
        &mut self,
        mut modified: Modified,
        subscript: Option<Sp<Subscript>>,
    ) -> UiuaResult<Node> {
        // Diagnostics
        if modified.modifier.value == Modifier::Primitive(Primitive::Un) {
            single_word_and(&modified.operands, |inverted| {
                if let Word::Array(arr) = &inverted.value
                    && arr_is_normal_di(arr)
                {
                    self.emit_diagnostic(
                        format!(
                            "Prefer `{}{}` ({}{}) over `{}[{}{}]`",
                            Primitive::Un,
                            Primitive::Couple,
                            Primitive::Un.name(),
                            Primitive::Couple.name(),
                            Primitive::Un,
                            Primitive::Dip,
                            Primitive::Identity
                        ),
                        DiagnosticKind::Style,
                        modified.modifier.span.clone().merge(inverted.span.clone()),
                    );
                }
            });
        }
        let mut op_count = modified.code_operands().count();

        // De-sugar function pack
        if op_count == 1 {
            let operand = modified.code_operands().next().unwrap();
            if let Some(node) =
                self.desugar_function_pack(&modified.modifier, operand, subscript.clone())?
            {
                return Ok(node);
            }
        }

        let required_ops =
            (modified.modifier.value).subscript_margs(subscript.as_ref().map(|s| &s.value));
        if op_count < required_ops {
            // Warn about not enough args
            let warn_not_enough = match &modified.modifier.value {
                Modifier::Primitive(Primitive::Dip | Primitive::Gap) => false,
                Modifier::Macro(mac) => mac.caret_span.is_none(),
                _ => true,
            };
            if warn_not_enough {
                let message = if op_count == 0 {
                    if required_ops == 1 {
                        format!("{} should be passed an operand", modified.modifier.value)
                    } else {
                        format!(
                            "{} should be passed {} operands",
                            modified.modifier.value, required_ops
                        )
                    }
                } else {
                    format!(
                        "{} should be passed {} operands, but only {} {} provided",
                        modified.modifier.value,
                        required_ops,
                        op_count,
                        if op_count == 1 { "was" } else { "were" }
                    )
                };
                self.emit_diagnostic(
                    message,
                    DiagnosticKind::Advice,
                    modified.modifier.span.clone(),
                )
            }
            // Fill args
            let missing = required_ops - op_count;
            let span = modified.modifier.span.clone();
            for _ in 0..missing {
                modified.operands.push(span.clone().sp(Word::Func(Func {
                    signature: None,
                    lines: Vec::new(),
                    closed: false,
                })));
            }
            op_count = modified.code_operands().count();
        }
        if op_count == required_ops {
            // Inlining
            if let Some(node) = self.inline_modifier(&modified, subscript)? {
                return Ok(node);
            }
        } else {
            let strict_args = match &modified.modifier.value {
                Modifier::Primitive(Primitive::Fork | Primitive::Bracket) => false,
                Modifier::Primitive(_) => true,
                Modifier::Macro(..) => false,
                Modifier::Ref(name) => (self.ref_bind(name)?)
                    .is_some_and(|(_, bind)| self.asm.index_macros.contains_key(&bind.index)),
            };
            if strict_args {
                // Validate operand count
                return Err(self.error(
                    modified.modifier.span.clone(),
                    format!(
                        "{} requires {} function argument{}, but {} {} provided",
                        modified.modifier.value,
                        modified.modifier.value.args(),
                        if modified.modifier.value.args() == 1 {
                            ""
                        } else {
                            "s"
                        },
                        op_count,
                        if op_count == 1 { "was" } else { "were" }
                    ),
                ));
            } else if let Some(node) = self.inline_modifier(&modified, subscript)? {
                return Ok(node);
            }
        }
        // Handle macros
        let prim = match modified.modifier.value {
            Modifier::Primitive(prim) if prim.modifier_args().is_none() => {
                return self.prim_args_macro(prim, modified.modifier.span, modified.operands);
            }
            Modifier::Primitive(prim) => prim,
            Modifier::Ref(r) => {
                return self.modifier_ref(r, modified.modifier.span, modified.operands);
            }
            Modifier::Macro(mac) => {
                return self.inline_macro(*mac, modified.modifier.span, modified.operands);
            }
        };

        let span = self.add_span(modified.modifier.span.clone());

        // Compile operands
        let ops = self.modifier_operands(&modified.modifier.value, modified.operands)?;

        Ok(Node::Mod(prim, ops, span))
    }
    /// Compile modifier args
    fn modifier_operands(
        &mut self,
        modifier: &Modifier,
        mut words: Vec<Sp<Word>>,
    ) -> UiuaResult<EcoVec<SigNode>> {
        words.reverse();
        let mut nodes: EcoVec<_> = (words.into_iter())
            .filter(|w| w.value.is_code())
            .map(|w| self.modifier_operand(modifier, w))
            .collect::<UiuaResult<_>>()?;
        nodes.make_mut().reverse();
        Ok(nodes)
    }
    fn modifier_operand(&mut self, _modifier: &Modifier, word: Sp<Word>) -> UiuaResult<SigNode> {
        self.word_sig(word)
    }
    fn monadic_modifier_op(&mut self, m: &Modified) -> UiuaResult<(SigNode, CodeSpan)> {
        let operand = m.code_operands().next().unwrap().clone();
        let span = operand.span.clone();
        self.modifier_operand(&m.modifier.value, operand)
            .map(|sn| (sn, span))
    }
    fn dyadic_modifier_ops(
        &mut self,
        m: &Modified,
    ) -> UiuaResult<(SigNode, SigNode, CodeSpan, CodeSpan)> {
        assert_eq!(2, m.code_operands().count());
        let mut operands = m.code_operands().cloned();
        let a_op = operands.next().unwrap();
        let b_op = operands.next().unwrap();
        let a_span = a_op.span.clone();
        let b_span = b_op.span.clone();
        let b = self.modifier_operand(&m.modifier.value, b_op)?;
        let a = self.modifier_operand(&m.modifier.value, a_op)?;
        Ok((a, b, a_span, b_span))
    }
    /// Inline a modifier
    pub(super) fn inline_modifier(
        &mut self,
        modified: &Modified,
        subscript: Option<Sp<Subscript>>,
    ) -> UiuaResult<Option<Node>> {
        use Primitive::*;
        let Modifier::Primitive(prim) = modified.modifier.value else {
            return Ok(None);
        };

        // Validation
        self.handle_primitive_experimental(prim, &modified.modifier.span);
        self.handle_primitive_deprecation(prim, &modified.modifier.span);

        Ok(Some(match prim {
            Gap => {
                let (SigNode { mut node, .. }, _) = self.monadic_modifier_op(modified)?;
                let span = self.add_span(modified.modifier.span.clone());
                node.prepend(Node::Prim(Pop, span));
                node
            }
            On => {
                let (sn, _) = self.monadic_modifier_op(modified)?;
                if let Some(n) = subscript
                    .and_then(|sub| {
                        self.subscript_int_only(&sub, &On.format())
                            .map(|n| self.positive_subscript(n, On, &sub.span))
                    })
                    .filter(|&n| n > 1)
                {
                    let span = self.add_span(modified.modifier.span.clone());
                    Node::ImplMod(ImplPrimitive::OnSub(n), eco_vec![sn], span)
                } else {
                    match sn.node {
                        Node::Prim(Identity, spandex) => {
                            let inner_span =
                                (self.get_span(spandex).code()).unwrap_or_else(CodeSpan::dummy);
                            let span =
                                self.add_span(modified.modifier.span.clone().merge(inner_span));
                            Node::Prim(Dup, span)
                        }
                        // _ if sn.sig == (0, 1) => Node::from([
                        //     sn.node,
                        //     Node::Prim(Flip, self.add_span(modified.modifier.span.clone())),
                        // ]),
                        _ => {
                            let prim = if sn.sig.args() == 0 { Dip } else { On };
                            let span = self.add_span(modified.modifier.span.clone());
                            Node::Mod(prim, eco_vec![sn], span)
                        }
                    }
                }
            }
            By => {
                let (mut sn, _) = self.monadic_modifier_op(modified)?;
                let span = self.add_span(modified.modifier.span.clone());
                if let Some(n) = subscript
                    .and_then(|sub| {
                        self.subscript_int_only(&sub, &By.format())
                            .map(|n| self.positive_subscript(n, By, &sub.span))
                    })
                    .filter(|&n| n > 1)
                {
                    if n == sn.sig.args() {
                        self.emit_diagnostic(
                            format!(
                                "Prefer {} over subscripted {} here",
                                Below.format(),
                                By.format()
                            ),
                            DiagnosticKind::Style,
                            modified.modifier.span.clone(),
                        )
                    }
                    Node::ImplMod(ImplPrimitive::BySub(n), eco_vec![sn], span)
                } else if sn.sig.args() == 0 {
                    sn.node.prepend(Node::Prim(Identity, span));
                    sn.node
                } else {
                    Node::Mod(By, eco_vec![sn], span)
                }
            }
            Reach => func!({
                let (f, g) = if (subscript.as_ref()).is_some_and(|sub| sub.value.side.is_some()) {
                    let (f, g, ..) = self.dyadic_modifier_ops(modified)?;
                    (f, g)
                } else {
                    let (sn, _) = self.monadic_modifier_op(modified)?;
                    (sn, SigNode::default())
                };
                let span = self.add_span(modified.modifier.span.clone());
                let mut dip_count = 1;
                let mut pop_count = 1;
                let mut side = None;
                if let Some(subscript) =
                    subscript.map(|sub| self.validate_subscript_int(sub, &Reach.format()))
                {
                    if let Some(n) = subscript.value.num {
                        dip_count = self.positive_subscript(n, Reach, &subscript.span);
                    }
                    if let Some(ss) = subscript.value.side {
                        side = Some(ss.side);
                        pop_count = ss.n.unwrap_or_else(|| match ss.side {
                            SubSide::Left => f.sig.args(),
                            SubSide::Right => g.sig.args(),
                        });
                    }
                }
                let select_kept = Node::from_iter(repeat_n(Node::Prim(Pop, span), pop_count))
                    .sig_node()
                    .unwrap()
                    .dipped(dip_count, span)
                    .node;
                match side {
                    None => Node::from([select_kept, f.node]),
                    Some(side) => {
                        let select_popped = SigNode::default()
                            .dipped(pop_count, span)
                            .gapped(dip_count, span)
                            .node;
                        Node::Mod(
                            Fork,
                            match side {
                                SubSide::Left => eco_vec![
                                    Node::from([select_popped, f.node]).sig_node().unwrap(),
                                    Node::from([select_kept, g.node]).sig_node().unwrap(),
                                ],
                                SubSide::Right => eco_vec![
                                    Node::from([select_kept, f.node]).sig_node().unwrap(),
                                    Node::from([select_popped, g.node]).sig_node().unwrap(),
                                ],
                            },
                            span,
                        )
                    }
                }
            }),
            Dip => func!({
                let (f, _) = self.monadic_modifier_op(modified)?;
                let span = modified.modifier.span.clone();
                match f.node {
                    Node::Mod(Dip, args, spandex) => {
                        let inner_span =
                            (self.get_span(spandex).code()).unwrap_or_else(CodeSpan::dummy);
                        let span = self.add_span(span.merge(inner_span));
                        Node::ImplMod(ImplPrimitive::DipN(2), args, span)
                    }
                    Node::ImplMod(ImplPrimitive::DipN(n), args, spandex) => {
                        let inner_span =
                            (self.get_span(spandex).code()).unwrap_or_else(CodeSpan::dummy);
                        let span = self.add_span(span.merge(inner_span));
                        Node::ImplMod(ImplPrimitive::DipN(n + 1), args, span)
                    }
                    Node::Prim(Identity, spandex) => {
                        let inner_span =
                            (self.get_span(spandex).code()).unwrap_or_else(CodeSpan::dummy);
                        let span = self.add_span(span.merge(inner_span));
                        Node::ImplMod(ImplPrimitive::DipN(2), eco_vec![SigNode::default()], span)
                    }
                    _ => Node::Mod(Dip, eco_vec![f], self.add_span(span)),
                }
            }),
            Fork if modified.code_operands().count() == 2 => {
                let (f, g, f_span, _) = self.dyadic_modifier_ops(modified)?;
                if !modified.pack_expansion && f.node.as_primitive() == Some(Primitive::Identity) {
                    self.emit_diagnostic(
                        "Prefer `⟜` over `⊃∘` for clarity",
                        DiagnosticKind::Style,
                        modified.modifier.span.clone().merge(f_span),
                    );
                }
                let span = self.add_span(modified.modifier.span.clone());
                match (f.sig.args(), g.sig.args()) {
                    (0, _) => Node::from_iter([g.node, f.node]),
                    (n, 0) => Node::from_iter([g.dipped(n, span).node, f.node]),
                    _ => Node::Mod(Fork, eco_vec![f, g], span),
                }
            }
            Both => {
                func!({
                    let (mut sub, sub_span) = subscript.map_or((Subscript::from(2), None), |sub| {
                        let sub = self.validate_subscript_int(sub, &Both.format());
                        let sub_span = sub.span;
                        let sub = (sub.value)
                            .map_num(|n| self.positive_subscript(n, Both, &sub_span) as u32);
                        (sub, Some(sub_span))
                    });
                    let span = self.add_span(modified.modifier.span.clone());
                    let op = self.monadic_modifier_op(modified)?.0;
                    if op.sig.args() == 0 {
                        // No args, just N times
                        let n = sub.num.unwrap_or(2) as usize;
                        return Ok(Node::from_iter(repeat_n(op.node, n).flatten()));
                    } else if let Some((side, sub_span)) = sub.side.as_mut().zip(sub_span)
                        && let Some(side_n) = side.n
                        && side_n > op.sig.args()
                    {
                        self.add_error(
                            modified.modifier.span.clone().merge(sub_span),
                            format!(
                                "Sided {}'s quantifier cannot be greater than its \
                                        function's arguments, but {} > {}",
                                Primitive::Both.format(),
                                side_n,
                                op.sig.args()
                            ),
                        );
                        side.n = Some(op.sig.args());
                    }
                    if sub.num.unwrap_or(2) == 2 && sub.side.is_none() {
                        Node::Mod(Both, eco_vec![op], span)
                    } else {
                        Node::ImplMod(ImplPrimitive::BothImpl(sub), eco_vec![op], span)
                    }
                })
            }
            Bracket => {
                let Some(sub) = subscript else {
                    return Ok(None);
                };
                let Some(sided) = self.subscript_sided_only(&sub, &Bracket.format()) else {
                    return Ok(None);
                };
                if sided.n == Some(0) {
                    return Ok(None);
                }
                func!({
                    let span = self.add_span(modified.modifier.span.clone());
                    if modified.code_operands().count() == 2 && sided.n.unwrap_or(1) == 1 {
                        let (a, b, _, _) = self.dyadic_modifier_ops(modified)?;
                        if a.sig.args() != 2 || b.sig.args() != 2 {
                            self.add_error(
                                modified.modifier.span.clone().merge(sub.span),
                                format!(
                                    "Sided {}'s functions must both have 2 arguments, \
                                    but their signatures are {} and {}.",
                                    Primitive::Bracket.format(),
                                    a.sig,
                                    b.sig
                                ),
                            );
                            Node::Mod(Bracket, eco_vec![a, b], span)
                        } else {
                            let sub_span = self.add_span(sub.span);
                            let mut node = match sided.side {
                                SubSide::Left => Node::Mod(
                                    On,
                                    eco_vec![Node::Prim(Flip, sub_span).sig_node().unwrap()],
                                    sub_span,
                                ),
                                SubSide::Right => Node::Mod(
                                    Dip,
                                    eco_vec![
                                        Node::ImplPrim(ImplPrimitive::Over, sub_span)
                                            .sig_node()
                                            .unwrap()
                                    ],
                                    sub_span,
                                ),
                            };
                            node.push(Node::Mod(Bracket, eco_vec![a, b], span));
                            node
                        }
                    } else {
                        let ops = self.modifier_operands(
                            &Modifier::Primitive(Bracket),
                            modified.operands.clone(),
                        )?;
                        Node::ImplMod(ImplPrimitive::SidedBracket(sided), ops, span)
                    }
                })
            }
            prim @ (With | Off) => {
                let (sn, _) = self.monadic_modifier_op(modified)?;
                let span = self.add_span(modified.modifier.span.clone());
                let sig = sn.sig;
                let sub_n = subscript
                    .and_then(|sub| {
                        self.subscript_int_only(&sub, &prim.format())
                            .map(|n| self.positive_subscript(n, prim, &sub.span))
                    })
                    .filter(|&n| n > 1);
                match sig.args() {
                    0 => self.add_error(
                        modified.modifier.span.clone(),
                        format!(
                            "{}'s function must take at least 1 argument, \
                            but its signature is {sig}",
                            prim.format()
                        ),
                    ),
                    1 => self.emit_diagnostic(
                        format!(
                            "Prefer {} over {} on monadic functions",
                            if prim == With { On } else { By }.format(),
                            prim.format(),
                        ),
                        DiagnosticKind::Style,
                        modified.modifier.span.clone(),
                    ),
                    _ => {}
                }
                let (inner, before) = match sn.sig.args() {
                    0 => (SigNode::new((2, 2), Node::Prim(Identity, span)), sn.node),
                    _ => (sn, Node::empty()),
                };
                Node::from_iter([
                    before,
                    if let Some(n) = sub_n {
                        let prim = if prim == Off {
                            if n == sig.args() {
                                self.emit_diagnostic(
                                    format!(
                                        "Prefer {} over subscripted {} here",
                                        Below.format(),
                                        Off.format()
                                    ),
                                    DiagnosticKind::Style,
                                    modified.modifier.span.clone(),
                                )
                            }
                            ImplPrimitive::OffSub(n)
                        } else {
                            ImplPrimitive::WithSub(n)
                        };
                        Node::ImplMod(prim, eco_vec![inner], span)
                    } else {
                        Node::Mod(prim, eco_vec![inner], span)
                    },
                ])
            }
            prim @ (Above | Below) => {
                let (sn, _) = self.monadic_modifier_op(modified)?;
                match (prim, sn.sig.args()) {
                    (_, 0) => {
                        self.emit_diagnostic(
                            format!("{} on a noadic function is redundant", prim.format()),
                            DiagnosticKind::Advice,
                            modified.modifier.span.clone(),
                        );
                        sn.node
                    }
                    (Below, 1) => {
                        self.emit_diagnostic(
                            format!(
                                "Prefer {} over {} for a monadic function",
                                By.format(),
                                prim.format()
                            ),
                            DiagnosticKind::Style,
                            modified.modifier.span.clone(),
                        );
                        let span = self.add_span(modified.modifier.span.clone());
                        Node::Mod(By, eco_vec![sn], span)
                    }
                    (Above, 1) => {
                        self.emit_diagnostic(
                            format!(
                                "Prefer {} over {} for a monadic function",
                                On.format(),
                                prim.format()
                            ),
                            DiagnosticKind::Style,
                            modified.modifier.span.clone(),
                        );
                        let span = self.add_span(modified.modifier.span.clone());
                        Node::Mod(On, eco_vec![sn], span)
                    }
                    _ => {
                        let span = self.add_span(modified.modifier.span.clone());
                        Node::Mod(prim, eco_vec![sn], span)
                    }
                }
            }
            Slf => {
                let (SigNode { mut node, sig }, _) = self.monadic_modifier_op(modified)?;
                if sig.args() < 2 {
                    self.add_error(
                        modified.modifier.span.clone(),
                        format!(
                            "{}'s function must take at least 2 arguments, \
                            but its signature is {sig}",
                            Slf.format()
                        ),
                    );
                    return Ok(Some(node));
                }
                let span = self.add_span(modified.modifier.span.clone());
                if let Some(sub) =
                    subscript.map(|sub| self.validate_subscript_int(sub, &Slf.format()))
                {
                    let (sub, sub_span) = sub.into();
                    self.subscript_experimental(Slf, &sub_span);
                    if sub.num.is_some() {
                        let message =
                            format!("{} does not accept numeric subscripts", Slf.format());
                        self.add_error(sub_span.clone(), message)
                    }
                    if let Some(side) = sub.side {
                        let n = if let Some(n) = side.n {
                            match n.cmp(&sig.args()) {
                                Ordering::Greater => {
                                    let message = format!(
                                        "{} side quantifier {n} exceeds outputs of signature {sig}",
                                        Slf.format()
                                    );
                                    self.add_error(sub_span, message);
                                }
                                Ordering::Equal => {
                                    let message = format!(
                                        "{} side quantifier {n} with signature {sig} is redundant",
                                        Slf.format()
                                    );
                                    self.emit_diagnostic(message, DiagnosticKind::Advice, sub_span);
                                }
                                Ordering::Less => {}
                            }
                            n
                        } else {
                            2
                        };
                        let mut dups = if n == 0 {
                            Node::Prim(Pop, span)
                        } else {
                            Node::from_iter(repeat_n(Node::Prim(Dup, span), n - 1))
                        };
                        if side.side == SubSide::Right && n < sig.args() {
                            dups = dups.sig_node().unwrap().dipped(sig.args() - n, span).node;
                        }
                        node.prepend(dups);
                        return Ok(Some(node));
                    }
                }
                for _ in 0..sig.args() - 1 {
                    node.prepend(Node::Prim(Dup, span));
                }
                node
            }
            Backward => {
                let (SigNode { mut node, sig }, _) = self.monadic_modifier_op(modified)?;
                let side = subscript.and_then(|sub| {
                    self.subscript_side_only(&sub, &Backward.format())
                        .map(|side| sub.span.sp(side))
                });
                if let Some(side) = side {
                    self.subscript_experimental(Backward, &side.span);
                    if sig.args() < 2 {
                        self.add_error(
                            modified.modifier.span.clone(),
                            format!(
                                "Sided {}'s function must take at least 2 arguments, \
                                but its signature is {sig}",
                                Backward.format(),
                            ),
                        );
                    }
                    let span = self.add_span(modified.modifier.span.clone());
                    let mut flip = Node::Prim(Flip, span);
                    if side.value == SubSide::Right {
                        flip = (flip.sig_node().unwrap())
                            .dipped(sig.args().saturating_sub(2), span)
                            .node;
                    }
                    node.prepend(flip);
                } else {
                    match sig.args() {
                        1 => {
                            self.experimental_error_it(&modified.modifier.span.clone(), || {
                                format!("Monadic {}", Backward.format())
                            });
                            let span = self.add_span(modified.modifier.span.clone());
                            node.prepend(Node::Prim(Flip, span));
                        }
                        2 => {
                            let span = self.add_span(modified.modifier.span.clone());
                            node.prepend(Node::Prim(Flip, span));
                        }
                        3 => {
                            self.experimental_error_it(&modified.modifier.span.clone(), || {
                                format!("Triadic {}", Backward.format())
                            });
                            let span = self.add_span(modified.modifier.span.clone());
                            node.prepend(Node::Prim(Flip, span));
                        }
                        4 => {
                            let span = self.add_span(modified.modifier.span.clone());
                            node.prepend(Node::Mod(
                                Dip,
                                eco_vec![Node::Prim(Flip, span).sig_node().unwrap()],
                                span,
                            ));
                        }
                        _ => {
                            self.add_error(
                                modified.modifier.span.clone(),
                                format!(
                                    "Non-sided {}'s function must take between 1 and 4 arguments, \
                                    but its signature is {sig}",
                                    Backward.format(),
                                ),
                            );
                        }
                    }
                }
                node
            }
            Content => {
                let mut sn = self.monadic_modifier_op(modified)?.0;
                let span = self.add_span(modified.modifier.span.clone());
                sn.node.prepend(
                    Node::ImplPrim(ImplPrimitive::UnBox(true), span)
                        .sig_node()
                        .unwrap()
                        .on_all(sn.sig.args(), span)
                        .node,
                );
                sn.node
            }
            Evert => {
                let sn = self.monadic_modifier_op(modified)?.0;
                let span = self.add_span(modified.modifier.span.clone());
                // Some eversions can be implemented by fixing the arguments to match ranks
                fn fixable(node: &Node) -> bool {
                    match node {
                        Node::Run(nodes) => nodes.iter().all(fixable),
                        Node::Mod(prim, args, _) if prim.class() == PrimClass::Arguments => {
                            args.iter().all(|sn| fixable(&sn.node))
                        }
                        Node::ImplMod(ImplPrimitive::BothImpl(_), args, _) => {
                            args.iter().all(|sn| fixable(&sn.node))
                        }
                        &Node::Prim(prim, _) if prim != Identity => [
                            PrimClass::MonadicPervasive,
                            PrimClass::DyadicPervasive,
                            PrimClass::Arguments,
                        ]
                        .contains(&prim.class()),
                        _ => false,
                    }
                }
                // Some eversions can be implemented as ≡₁
                fn rows1able(node: &Node) -> Option<usize> {
                    if let Node::Mod(Reduce, args, span) = node
                        && let [f] = args.as_slice()
                        && f.node
                            .as_primitive()
                            .is_some_and(|p| p.class() == PrimClass::DyadicPervasive)
                    {
                        Some(*span)
                    } else {
                        None
                    }
                }
                let mut nodes = EcoVec::new();
                let mut iter = sn.node.into_iter().peekable();
                while let Some(node) = iter.next() {
                    if let Some(span) = rows1able(&node) {
                        nodes.push(Node::ImplMod(
                            ImplPrimitive::RowsSub(1i32.into(), false),
                            eco_vec![node.sig_node().unwrap()],
                            span,
                        ));
                    } else {
                        let is_fixable = fixable(&node);
                        let mut inner_nodes = vec![node];
                        while let Some(node) =
                            iter.next_if(|n| fixable(n) == is_fixable && rows1able(n).is_none())
                        {
                            inner_nodes.push(node);
                        }
                        let sn = Node::from_iter(inner_nodes).sig_node().unwrap();
                        if is_fixable {
                            nodes.push(Node::ImplMod(
                                ImplPrimitive::FixMatchRanks,
                                eco_vec![sn],
                                span,
                            ))
                        } else {
                            let retropose = Node::ImplPrim(ImplPrimitive::Retropose, span)
                                .sig_node()
                                .unwrap();
                            let sig = sn.sig;
                            nodes.push(retropose.clone().on_all(sig.args(), span).node);
                            nodes.push(sn.node);
                            nodes.push(retropose.on_all(sig.outputs(), span).node);
                        }
                    }
                }
                Node::from_iter(nodes)
            }
            Repeat => {
                let (sn, span) = self.monadic_modifier_op(modified)?;
                let spandex = self.add_span(modified.modifier.span.clone());
                let mut node = if let Some((inv, inv_sig)) = sn
                    .node
                    .un_inverse(&self.asm)
                    .ok()
                    .and_then(|inv| inv.sig().ok().map(|sig| (inv, sig)))
                    .filter(|(_, inv_sig)| sn.sig.is_compatible_with(*inv_sig))
                {
                    // If an inverse for repeat's function exists we use a special
                    // implementation that allows for negative repeatition counts
                    if sn.sig.inverse() != inv_sig {
                        self.add_error(
                            span,
                            format!(
                                "Repeated function's inverse must have \
                                the inverse signature, but their signatures \
                                are {} and {}",
                                sn.sig, inv_sig
                            ),
                        )
                    }
                    Node::ImplMod(
                        ImplPrimitive::RepeatWithInverse,
                        eco_vec![sn, SigNode::new(inv_sig, inv)],
                        spandex,
                    )
                } else {
                    Node::Mod(Primitive::Repeat, eco_vec![sn], spandex)
                };
                if let Some(n) =
                    subscript.and_then(|sub| self.subscript_int_only(&sub, &Repeat.format()))
                {
                    node.prepend(Node::new_push(n, spandex));
                }
                node
            }
            Tuples => {
                let (sn, _) = self.monadic_modifier_op(modified)?;
                let span = self.add_span(modified.modifier.span.clone());
                let nos = subscript.and_then(|sub| {
                    self.subscript_int_or_side(&sub, &Tuples.format())
                        .map(|nos| sub.span.sp(nos))
                });
                match nos {
                    Some(Sp {
                        value: SubNOrSide::N(n),
                        span: sub_span,
                    }) => {
                        if sn.sig.args() != 2 {
                            self.add_error(
                                modified.modifier.span.clone().merge(sub_span),
                                format!(
                                    "Numeric subscripted {} requires a dyadic function, \
                                    but the signature is {}",
                                    Primitive::Tuples.format(),
                                    sn.sig
                                ),
                            );
                        }
                        Node::from([
                            Node::new_push(n, span),
                            Node::Mod(Primitive::Tuples, eco_vec![sn], span),
                        ])
                    }
                    Some(Sp {
                        value: SubNOrSide::Side(side),
                        span: sub_span,
                    }) => {
                        if sn.sig.args() != 1 {
                            self.add_error(
                                modified.modifier.span.clone().merge(sub_span),
                                format!(
                                    "Sided {} requires a monadic function, \
                                    but the signature is {}",
                                    Primitive::Tuples.format(),
                                    sn.sig
                                ),
                            );
                        }
                        Node::ImplMod(ImplPrimitive::SidedTuples(side), eco_vec![sn], span)
                    }
                    None => Node::Mod(Primitive::Tuples, eco_vec![sn], span),
                }
            }
            Stencil => {
                let (sn, _) = self.monadic_modifier_op(modified)?;
                let span = self.add_span(modified.modifier.span.clone());
                let (mut n, mut side) = (None, None);
                if let Some(sub) = subscript {
                    let sub = self.validate_subscript_int(sub, &Stencil.format());
                    n = sub.value.num;
                    if let Some(ss) = sub.value.side {
                        side = Some(ss.side);
                        if ss.n.is_some() {
                            self.add_error(
                                modified.modifier.span.clone().merge(sub.span.clone()),
                                format!("Sided {} may not have a quantifier", Stencil.format()),
                            );
                        }
                    }
                }
                let mut node = if let Some(side) = side {
                    Node::ImplMod(ImplPrimitive::SidedStencil(side), eco_vec![sn], span)
                } else {
                    Node::Mod(Stencil, eco_vec![sn], span)
                };
                if let Some(n) = n {
                    node.prepend(Node::new_push(n, span));
                }
                node
            }
            Un => {
                let (sn, span) = self.monadic_modifier_op(modified)?;
                invert::dbgln!("\n//////////////\n// begin UN //\n//////////////");
                self.add_span(span.clone());
                let mut normal = sn.un_inverse(&self.asm);
                if let Err(e) = &mut normal {
                    match sn.node {
                        Node::Prim(Pretty, _) => *e = InversionError::Pretty,
                        Node::Prim(Now, _) => *e = InversionError::Now,
                        _ => {}
                    }
                }
                invert::dbgln!("////////////\n// end UN //\n////////////\n");
                if let Ok(Node::CustomInverse(..)) = normal.as_ref().map(|sn| &sn.node) {
                    normal.unwrap().node
                } else {
                    let cust = CustomInverse {
                        normal,
                        un: Some(sn),
                        ..Default::default()
                    };
                    let span = self.add_span(modified.modifier.span.clone());
                    Node::CustomInverse(cust.into(), span)
                }
            }
            Anti => {
                let (sn, span) = self.monadic_modifier_op(modified)?;
                invert::dbgln!("\n////////////////\n// begin ANTI //\n////////////////");
                self.add_span(span.clone());
                let normal = sn.anti_inverse(&self.asm);
                let cust = CustomInverse {
                    normal,
                    anti: Some(sn),
                    ..Default::default()
                };
                let span = self.add_span(modified.modifier.span.clone());
                invert::dbgln!("//////////////\n// end ANTI //\n//////////////\n");
                Node::CustomInverse(cust.into(), span)
            }
            Under => {
                let sub_side = subscript.and_then(|sub| {
                    self.subscript_experimental(Under, &sub.span);
                    self.subscript_side_only(&sub, &Under.format())
                        .map(|side| sub.span.sp(side))
                });
                let (f, g, f_span, g_span) = self.dyadic_modifier_ops(modified)?;
                invert::dbgln!("\n/////////////////\n// begin UNDER //\n/////////////////");
                let normal = {
                    let (f_before, mut f_after) = f
                        .under_inverse(g.sig, false, &self.asm)
                        .map_err(|e| self.error(f_span.clone(), e))?;
                    if let Some(ss) = sub_side
                        && ss.value == SubSide::Right
                        && g.sig.outputs() > f_after.sig.args()
                    {
                        let span = self.add_span(ss.span);
                        let depth = g.sig.outputs() - f_after.sig.args();
                        f_after = f_after.dipped(depth, span);
                    }
                    let mut node = f_before.node;
                    node.push(g.node.clone());
                    node.push(f_after.node);
                    let sig = self.sig_of(&node, &f_span)?;
                    SigNode::new(sig, node)
                };
                let un = {
                    let (f_before, f_after) =
                        f.node.under_inverse(g.sig, true, &self.asm).map_err(|e| {
                            let span = (e.span().map(|s| self.get_span(s)))
                                .unwrap_or_else(|| f_span.clone().into());
                            self.error(span, e)
                        })?;
                    let un = (g.node.un_inverse(&self.asm).ok())
                        .map(|g_inv| -> UiuaResult<SigNode> {
                            let mut node = f_before;
                            node.push(g_inv);
                            node.push(f_after);
                            let sig = self.sig_of(&node, &f_span)?;
                            Ok(SigNode::new(sig, node))
                        })
                        .transpose()?;
                    un.filter(|un_sn| un_sn.sig == normal.sig.inverse())
                };
                // TODO: either not dummy the g_sig or explain it I guess
                let under = if let Ok((g_before, g_after)) =
                    g.node.under_inverse(Signature::default(), false, &self.asm)
                {
                    let (f_b_before, f_b_after) = f
                        .under_inverse(g.sig, false, &self.asm)
                        .map_err(|e| self.error(f_span.clone(), e))?;
                    let (f_a_before, f_a_after) = f
                        .under_inverse(g.sig, true, &self.asm)
                        .map_err(|e| self.error(f_span.clone(), e))?;
                    let g_sn_before = SigNode::new(self.sig_of(&g_before, &g_span)?, g_before);
                    let g_sn_after = SigNode::new(self.sig_of(&g_after, &g_span)?, g_after);
                    // g must be able to push and pop its context values
                    // without conflicting with f's use of the under stack;
                    // each half of g is performed modified by under f
                    // including the under stack effects of g
                    // while the under stack effects of f
                    // remain an implementation detail.
                    let dip_by = f_b_before.sig.under_outputs();
                    // TODO: sanity check under sigs match
                    let spangled = self.add_span(g_span);
                    let mut before = f_b_before.node;
                    // In order to keep direct under stack manipulation
                    // contained to PushUnder and PopUnder,
                    before.push(Node::PopUnder(dip_by, spangled));
                    // f's context values are stored "above"
                    // g's inputs and outputs,
                    before.push(g_sn_before.dipped(dip_by, spangled).into());
                    // which is to say, inside DipN with only
                    // brief jaunts through the main stack.
                    before.push(Node::PushUnder(dip_by, spangled));
                    before.push(f_b_after.node);
                    let mut after = f_a_before.node;
                    // The same is done for the inverse.
                    after.push(Node::PopUnder(dip_by, spangled));
                    after.push(g_sn_after.dipped(dip_by, spangled).into());
                    after.push(Node::PushUnder(dip_by, spangled));
                    after.push(f_a_after.node);
                    let span = modified.modifier.span.clone();
                    let sig_b = self.sig_of(&before, &span)?;
                    let sig_a = self.sig_of(&after, &span)?;
                    Some((SigNode::new(sig_b, before), SigNode::new(sig_a, after)))
                } else if normal.sig.args() == normal.sig.outputs() {
                    un.clone().map(|un| (normal.clone(), un))
                } else {
                    None
                };
                let cust = CustomInverse {
                    normal: Ok(normal),
                    un,
                    under,
                    ..Default::default()
                };
                let span = self.add_span(modified.modifier.span.clone());
                invert::dbgln!("///////////////\n// end UNDER //\n///////////////\n");
                Node::CustomInverse(cust.into(), span)
            }
            Obverse => {
                // Empty inverse case, where only one function is supplied
                let (sn, span) = self.monadic_modifier_op(modified)?;
                let spandex = self.add_span(span.clone());
                let un = if sn.sig.args() == sn.sig.outputs() {
                    Some(SigNode::new(sn.sig, Node::empty()))
                } else {
                    None
                };
                let mut cust = CustomInverse {
                    normal: Ok(sn.clone()),
                    un,
                    anti: None,
                    under: Some((sn.clone(), SigNode::default())),
                    is_obverse: true,
                };
                if sn.sig.anti() == Some(sn.sig) {
                    cust.anti = Some(sn.clone());
                }
                let set_inverses = SetInverses {
                    un: cust.un.is_some(),
                    anti: cust.anti.is_some(),
                    under: cust.under.is_some(),
                };
                self.code_meta
                    .obverses
                    .insert(modified.modifier.span.clone(), set_inverses);
                if let Some(sig_decl) = self.code_meta.function_sigs.get_mut(&span) {
                    sig_decl.set_inverses = set_inverses;
                }
                Node::CustomInverse(cust.into(), spandex)
            }
            Try => self.try_(
                modified.code_operands().cloned().collect(),
                modified.modifier.span.clone(),
                false,
            )?,
            Pattern => self.try_(
                modified.code_operands().cloned().collect(),
                modified.modifier.span.clone(),
                true,
            )?,
            Switch => self.switch(
                modified.code_operands().cloned().collect(),
                modified.modifier.span.clone(),
            )?,
            Fill => {
                let mut operands = modified.code_operands().rev().cloned();

                // Filled function
                let mode = replace(&mut self.pre_eval_mode, PreEvalMode::Lsp);
                let in_fill = replace(&mut self.in_fill, true);
                let f = self.word_sig(operands.next().unwrap());
                self.pre_eval_mode = mode;
                self.in_fill = in_fill;
                let f = f?;

                // Get-fill function
                let fill_word = operands.next().unwrap();
                let fill = self.word_sig(fill_word)?;
                let span = self.add_span(modified.modifier.span.clone());
                if let Some(side) = subscript.and_then(|sub| {
                    let side = self.subscript_side_only(&sub, &Fill.format())?;
                    self.experimental_error_it(&sub.span, || format!("Sided {}", Fill.format()));
                    Some(side)
                }) {
                    Node::ImplMod(ImplPrimitive::SidedFill(side), eco_vec![fill, f], span)
                } else {
                    Node::Mod(Primitive::Fill, eco_vec![fill, f], span)
                }
            }
            Comptime => {
                let word = modified.code_operands().next().unwrap().clone();
                self.do_comptime("comptime's", word, &modified.modifier.span)?
            }
            Each => {
                // Each pervasive
                let sub = subscript.and_then(|sub| {
                    self.subscript_int_or_side(&sub, &Each.format())
                        .map(|n| (n, sub.span))
                });
                let operand = modified.code_operands().next().unwrap().clone();
                let op_span = operand.span.clone();
                let full_span = modified.modifier.span.clone().merge(op_span);
                let words_look_pervasive = sub
                    .as_ref()
                    .is_none_or(|(nos, _)| matches!(nos, SubNOrSide::N(0)))
                    && words_look_pervasive(slice::from_ref(&operand));
                let sn = self.word_sig(operand)?;
                if words_look_pervasive {
                    self.emit_diagnostic(
                        if let Some((prim, _)) = sn
                            .node
                            .as_flipped_primitive()
                            .filter(|(prim, _)| prim.class().is_pervasive())
                        {
                            format!(
                                "{} is pervasive, so {} is redundant here.",
                                prim.format(),
                                Each.format(),
                            )
                        } else {
                            format!(
                                "{m}'s function is pervasive, \
                                so {m} is redundant here.",
                                m = Each.format(),
                            )
                        },
                        DiagnosticKind::Advice,
                        full_span.clone(),
                    );
                }
                let span = self.add_span(modified.modifier.span.clone());
                if let Some((nos, nos_span)) = sub.filter(|&(n, _)| n != 0) {
                    if nos == SubNOrSide::N(-1) {
                        Node::Mod(Rows, eco_vec![sn], span)
                    } else {
                        match nos {
                            SubNOrSide::N(n) => {
                                Node::ImplMod(ImplPrimitive::EachSub(n), eco_vec![sn], span)
                            }
                            SubNOrSide::Side(side) => {
                                self.experimental_error_it(&nos_span, || {
                                    format!("Sided {}", Primitive::Each.format())
                                });
                                let sub_span = self.add_span(nos_span);
                                let mut node = match side {
                                    SubSide::Left => Node::Prim(Fix, sub_span),
                                    SubSide::Right => match sn.sig.args() {
                                        0 => Node::empty(),
                                        1 => Node::Prim(Fix, sub_span),
                                        n => {
                                            Node::Prim(Fix, sub_span)
                                                .sig_node()
                                                .unwrap()
                                                .dipped(n.saturating_sub(1), sub_span)
                                                .node
                                        }
                                    },
                                };
                                node.push(Node::Mod(Each, eco_vec![sn], span));
                                node
                            }
                        }
                    }
                } else {
                    Node::Mod(Each, eco_vec![sn], span)
                }
            }
            prim @ (Rows | Inventory) => {
                let (sn, _) = self.monadic_modifier_op(modified)?;
                let span = self.add_span(modified.modifier.span.clone());
                let Some(sub) = subscript else {
                    return Ok(Some(construct_extracted_monadic_modifier(
                        Node::Mod,
                        prim,
                        sn,
                        span,
                        self,
                    )));
                };
                let sub = self.validate_subscript_int(sub, &prim.format());
                let sub_span = sub.span;
                let mut sub = sub.value;
                if let Some(n) = &mut sub.num
                    && n.abs() > 10
                {
                    self.add_error(
                        sub_span.clone(),
                        format!("{} max subscript magnitude is 10", prim.format()),
                    );
                    *n = n.signum() * 10;
                }
                if let Some(side) = sub.side
                    && let Some(n) = side.n
                {
                    if n == 0 {
                        self.emit_diagnostic(
                            format!(
                                "{p} with sided subscripts with a \
                                0 quantifier can just be {p}",
                                p = prim.format()
                            ),
                            DiagnosticKind::Advice,
                            sub_span.clone(),
                        );
                    }
                    if n >= sn.sig.args() {
                        self.emit_diagnostic(
                            format!(
                                "Specifying {n} fixed arrays for a function \
                                with signature {} is probably not what you want",
                                sn.sig,
                            ),
                            DiagnosticKind::Advice,
                            sub_span.clone(),
                        );
                    }
                }
                construct_extracted_monadic_modifier(
                    Node::ImplMod,
                    ImplPrimitive::RowsSub(sub, prim == Inventory),
                    sn,
                    span,
                    self,
                )
            }
            Table => {
                // Normal table compilation, but get some diagnostics
                let (sn, span) = self.monadic_modifier_op(modified)?;
                if sn.sig.args() == 1 {
                    self.emit_diagnostic(
                        format!(
                            "{} with 1 argument is just {rows}. \
                            Use {rows} instead.",
                            Table.format(),
                            rows = Rows.format()
                        ),
                        DiagnosticKind::Advice,
                        span,
                    )
                }

                fn table_fork(sn: SigNode, table_span: usize, comp: &Compiler) -> Node {
                    match sn.node {
                        Node::Mod(Fork, args, fork_span)
                            if (args.iter()).all(|arg| arg.node.is_pure(&comp.asm))
                                && args.windows(2).all(|w| w[0].sig.args() == w[1].sig.args()) =>
                        {
                            let args: EcoVec<SigNode> = args
                                .into_iter()
                                .map(|arg| SigNode::new(arg.sig, table_fork(arg, table_span, comp)))
                                .collect();
                            Node::Mod(Fork, args, fork_span)
                        }
                        node => construct_extracted_monadic_modifier(
                            Node::Mod,
                            Table,
                            SigNode::new(sn.sig, node),
                            table_span,
                            comp,
                        ),
                    }
                }
                let table_span = self.add_span(modified.modifier.span.clone());
                if let Some(i) =
                    subscript.and_then(|sub| self.subscript_int_only(&sub, &Table.format()))
                {
                    Node::ImplMod(ImplPrimitive::TableSub(i), eco_vec![sn], table_span)
                } else {
                    table_fork(sn, table_span, self)
                }
            }
            Fold => {
                let (sn, _) = self.monadic_modifier_op(modified)?;
                if sn.sig.args() < sn.sig.outputs() {
                    self.experimental_error(&modified.modifier.span, || {
                        format!(
                            "{} with arguments < outputs is experimental. To use it, \
                            add `# Experimental!` to the top of the file.",
                            prim.format()
                        )
                    });
                }
                let span = self.add_span(modified.modifier.span.clone());
                Node::Mod(Fold, eco_vec![sn], span)
            }
            prim @ (Spawn | Pool) => {
                let recurses_before = self
                    .current_bindings
                    .last()
                    .map(|curr| curr.recurses)
                    .unwrap_or(0);
                let (sn, span) = self.monadic_modifier_op(modified)?;
                if let Some(curr) = self.current_bindings.last()
                    && curr.recurses > recurses_before
                {
                    self.add_error(span, format!("Cannot {prim} recursive function"))
                }
                let span = self.add_span(modified.modifier.span.clone());
                Node::Mod(prim, eco_vec![sn], span)
            }
            Quote => {
                let operand = modified.code_operands().next().unwrap().clone();
                let node = self.do_comptime("quote's", operand, &modified.modifier.span)?;
                let code: String = match node {
                    Node::Push(Value::Char(chars), _) if chars.rank() == 1 => {
                        chars.data.iter().collect()
                    }
                    Node::Push(Value::Char(chars), _) => {
                        return Err(self.error(
                            modified.modifier.span.clone(),
                            format!(
                                "quote's argument compiled to a \
                                rank {} array rather than a string",
                                chars.rank()
                            ),
                        ));
                    }
                    Node::Push(value, _) => {
                        return Err(self.error(
                            modified.modifier.span.clone(),
                            format!(
                                "quote's argument compiled to a \
                                {} array rather than a string",
                                value.type_name()
                            ),
                        ));
                    }
                    _ => {
                        return Err(self.error(
                            modified.modifier.span.clone(),
                            "quote's argument did not compile to a string",
                        ));
                    }
                };
                self.quote(&code, Some("quote".into()), &modified.modifier.span)?
            }
            Derivative => {
                let (sn, _) = self.monadic_modifier_op(modified)?;
                self.add_span(modified.modifier.span.clone());
                match derivative(&sn.node, &self.asm) {
                    Ok(node) => node,
                    Err(e) => {
                        self.add_error(
                            modified.modifier.span.clone(),
                            format!("Cannot differentiate. {e}"),
                        );
                        sn.node
                    }
                }
            }
            Integral => {
                let (sn, _) = self.monadic_modifier_op(modified)?;
                self.add_span(modified.modifier.span.clone());
                match integral(&sn.node, &self.asm) {
                    Ok(node) => node,
                    Err(e) => {
                        self.add_error(
                            modified.modifier.span.clone(),
                            format!("Cannot integrate. {e}"),
                        );
                        sn.node
                    }
                }
            }
            _ => return Ok(None),
        }))
    }
    // Compile an inline macro
    fn inline_macro(
        &mut self,
        mac: InlineMacro,
        span: CodeSpan,
        operands: Vec<Sp<Word>>,
    ) -> UiuaResult<Node> {
        // Track
        self.code_meta
            .inline_macros
            .insert(mac.func.span.clone(), ident_modifier_args(&mac.ident.value));
        Ok(if mac.caret_span.is_some() {
            let root = self.func(mac.func.value, mac.func.span.clone())?;
            let sig = self.sig_of(&root, &mac.func.span)?;
            let code_mac = CodeMacro {
                root: SigNode::new(sig, root),
                names: Default::default(),
            };
            self.code_macro(None, span, operands, code_mac)?
        } else {
            // Expand
            let items = mac.func.value.lines;
            let mut words = Vec::new();
            let mut errored = false;
            for item in items.into_iter().rev() {
                match item {
                    Item::Words(ws) => words.extend(ws),
                    item => {
                        if !errored {
                            self.add_error(
                                item.span().unwrap_or_else(|| span.clone()),
                                format!("Macro cannot contain {}s", item.kind_str()),
                            );
                            errored = true;
                        }
                    }
                }
            }
            self.expand_index_macro(None, &mut words, operands, SubNumOrVar::Var, span.clone())?;
            // Compile
            let node = self.suppress_diagnostics(|comp| comp.words(words))?;
            // Add
            let sig = self.sig_of(&node, &span)?;
            let func = (self.asm).add_function(
                FunctionId::Macro(None, span.clone()),
                sig,
                node,
                FunctionOrigin::Macro,
            );
            let span = self.add_span(span);
            Node::Call(func, span)
        })
    }
    fn modifier_ref(
        &mut self,
        r: Ref,
        modifier_span: CodeSpan,
        operands: Vec<Sp<Word>>,
    ) -> UiuaResult<Node> {
        let Some((path_binds, bind)) =
            self.ref_bind_impl(&r.path, &r.name, LookupPreference::Macro)?
        else {
            return Ok(Node::empty());
        };
        self.validate_bind(&r.name.value, bind, &r.name.span);
        self.code_meta
            .global_references
            .insert(r.name.span.clone(), bind.index);
        for (bind, comp) in path_binds.into_iter().zip(&r.path) {
            (self.code_meta.global_references).insert(comp.module.span.clone(), bind.index);
        }
        let binfo = &mut self.asm.bindings.make_mut()[bind.index];
        binfo.used = true;
        // Handle recursion depth
        self.comptime_depth += 1;
        if self.comptime_depth > MAX_COMPTIME_DEPTH {
            return Err(self.error(
                modifier_span.clone(),
                "Macro makes compilation recur too deep",
            ));
        }
        let node = if let Some(mac) = self.asm.index_macros.get(&bind.index).cloned() {
            // Index macros
            self.index_macro(mac, operands, SubNumOrVar::Var, r.name, bind, modifier_span)?
        } else if let Some(mac) = self.asm.code_macros.get(&bind.index).cloned() {
            // Code macros
            self.code_macro(Some(r.name.value), modifier_span, operands, mac)?
        } else if let Some((names, data_func)) =
            (self.asm.bindings.get(bind.index)).and_then(|binfo| match &binfo.kind {
                BindingKind::Module(m) => Some((m.names.clone(), m.data_func)),
                BindingKind::Scope(i) => {
                    let scope = self.higher_scopes.get(*i).unwrap_or(&self.scope);
                    Some((scope.names.clone(), scope.is_data_func))
                }
                _ => None,
            })
        {
            // Module import macro
            let call = names.get_last("Call");
            let (_, sn) = self.in_scope(ScopeKind::AllInModule, move |comp| {
                comp.scope.names.extend_from_other(names);
                comp.words_sig(operands)
            })?;
            let (mut node, sig) = sn.into();
            if data_func {
                // Data macro
                let BindingKind::Func(call_func) =
                    self.asm.bindings[call.unwrap().index].kind.clone()
                else {
                    unreachable!()
                };
                let mut call_node = self.asm[&call_func].clone();
                // Dip the constructor and insert the setter function
                // between the constructor and the call function
                // i.e. F!G  ->  F~Call G ⊙F~New
                call_node.as_mut_slice().rotate_left(1);
                let mut new_node = call_node.pop().unwrap();
                let span = self.add_span(modifier_span);
                new_node = (new_node.sig_node().unwrap())
                    .dipped(sig.args().saturating_sub(1), span)
                    .node;
                node.prepend(new_node);
                node.push(call_node);
            }
            node
        } else {
            Node::empty()
        };
        self.comptime_depth -= 1;
        Ok(node)
    }
    /// Compile a primitive as a macro specifying optional arguments
    fn prim_args_macro(
        &mut self,
        prim: Primitive,
        modifier_span: CodeSpan,
        operands: Vec<Sp<Word>>,
    ) -> UiuaResult<Node> {
        use crate::media::*;
        self.handle_primitive_experimental(prim, &modifier_span);
        let (args_prim, args) = match prim {
            Primitive::Map => (ImplPrimitive::MapArgs, MapParam::args()),
            Primitive::Layout => (ImplPrimitive::LayoutArgs, LayoutParam::args()),
            Primitive::Voxels => (ImplPrimitive::VoxelsArgs, VoxelsParam::args()),
            Primitive::GifEncode => {
                let inner = self.words_sig(operands)?;
                let span = self.add_span(modifier_span);
                return Ok(Node::ImplMod(ImplPrimitive::FoldGif, eco_vec![inner], span));
            }
            _ => return Err(self.error(modifier_span, format!("{prim} has no optional arguments"))),
        };
        let span = self.add_span(modifier_span);
        let (_, sn) = self.in_scope(ScopeKind::AllInModule, |comp| {
            // Bind field getters
            for (index, arg) in args.iter().enumerate() {
                let name = Ident::from(arg.name);
                let key = (prim, name.clone());
                if !comp.prim_arg_bindings.contains_key(&key) {
                    let node = Node::from([
                        Node::new_push(index, span),
                        Node::Prim(Primitive::Pick, span),
                        Node::ImplPrim(ImplPrimitive::UnBox(false), span),
                    ]);
                    let bind = Bind {
                        index: comp.next_bindex,
                        public: true,
                    };
                    comp.next_bindex += 1;
                    let func = comp.asm.add_function(
                        FunctionId::Named(name.clone()),
                        Signature::new(1, 1),
                        node,
                        FunctionOrigin::Macro,
                    );
                    let meta = BindingMeta {
                        comment: Some(arg.comment.into()),
                        ..Default::default()
                    };
                    comp.asm
                        .add_binding_at(bind, BindingKind::Func(func), None, meta);
                    comp.prim_arg_bindings.insert(key.clone(), bind.index);
                }
                let bind = Bind {
                    index: comp.prim_arg_bindings[&key],
                    public: true,
                };
                comp.scope.names.insert(name.clone(), bind);
            }
            // Compile words
            comp.words_sig(operands)
        })?;
        let len = args.len();
        let inner: Node = args
            .into_iter()
            .rev()
            .flat_map(|arg| {
                [
                    Node::new_push(arg.default, span),
                    Node::Label(arg.name.into(), span),
                ]
            })
            .collect();
        let constructor = Node::Array {
            len,
            inner: inner.into(),
            boxed: true,
            allow_ext: false,
            prim: Some(prim),
            span,
        }
        .sig_node()
        .unwrap();
        let (mut node, sig) = sn.into();
        node.prepend(constructor.dipped(sig.args().saturating_sub(1), span).node);
        node.push(Node::ImplPrim(args_prim, span));
        Ok(node)
    }
    pub(crate) fn index_macro(
        &mut self,
        mut mac: IndexMacro,
        operands: Vec<Sp<Word>>,
        subscript: SubNumOrVar,
        name: Sp<Ident>,
        bindex: Bind,
        ref_span: CodeSpan,
    ) -> UiuaResult<Node> {
        let span = self.add_span(ref_span.clone());
        Ok(match self.scope.kind {
            ScopeKind::Macro(Some(MacroBind {
                macro_index,
                expansion_index: Some(index),
            })) if macro_index == bindex.index => {
                // Recursive
                if let Some(sig) = mac.sig {
                    Node::CallMacro { index, sig, span }
                } else {
                    Node::empty()
                }
            }
            _ => {
                // Expand
                let full_span = self.expand_index_macro(
                    Some(name.value.clone()),
                    &mut mac.words,
                    operands,
                    subscript,
                    ref_span.clone(),
                )?;
                // Handle recursion
                // Recursive macros work by creating a binding for the expansion.
                // Recursive calls then call that binding.
                // We know that this is a recursive call if the scope tracks
                // a macro with the same index.
                let expansion_index = mac.recursive.then(|| {
                    let expansion_index = self.next_bindex;
                    let args = ident_modifier_args(&name.value);
                    // Add temporary binding
                    self.asm.add_binding_at(
                        Bind {
                            index: expansion_index,
                            public: false,
                        },
                        BindingKind::IndexMacro {
                            args,
                            subscript: false,
                        },
                        Some(ref_span.clone()),
                        BindingMeta::default(),
                    );
                    self.next_bindex += 1;
                    expansion_index
                });
                let macro_bind = MacroBind {
                    macro_index: bindex.index,
                    expansion_index,
                };
                // Compile
                let SigNode { node, sig } = self.suppress_diagnostics(|comp| {
                    comp.macro_scope(ScopedBindings::default(), Some(macro_bind), |comp| {
                        comp.words_sig(mac.words)
                    })
                })?;
                self.code_meta
                    .macro_expansions
                    .get_mut(&full_span)
                    .unwrap()
                    .2 = Some(sig);
                // Add
                let id = FunctionId::Macro(Some(name.value), name.span);
                let func = self.asm.add_function(id, sig, node, FunctionOrigin::Macro);
                if let Some(exp_index) = macro_bind.expansion_index {
                    self.asm.bindings.make_mut()[exp_index].kind = BindingKind::Func(func.clone());
                }
                Node::Call(func, span)
            }
        })
    }
    fn code_macro(
        &mut self,
        mac_name: Option<Ident>,
        modifier_span: CodeSpan,
        operands: Vec<Sp<Word>>,
        mac: CodeMacro,
    ) -> UiuaResult<Node> {
        let full_span = (modifier_span.clone()).merge(operands.last().unwrap().span.clone());
        // Collect operands as strings
        let mut operands: Vec<Sp<Word>> =
            operands.into_iter().filter(|w| w.value.is_code()).collect();
        if operands.len() == 1 {
            let operand = operands.remove(0);
            operands = match operand.value {
                Word::Pack(pack) => pack
                    .into_lexical_order()
                    .map(|b| b.map(Word::Func))
                    .collect(),
                word => vec![operand.span.sp(word)],
            };
        }
        let op_sigs = if mac.root.sig.args() == 2 {
            // If the macro function has 2 arguments, we pass the signatures
            // of the operands as well
            let mut sig_data: EcoVec<u8> = EcoVec::with_capacity(operands.len() * 2);
            // Track the length of the instructions and spans so
            // they can be discarded after signatures are calculated
            for op in &operands {
                let sn = self.word_sig(op.clone()).map_err(|e| {
                    let message = format!(
                        "This error occurred while compiling a macro operand. \
                        This was attempted because the macro function's \
                        signature is {}.",
                        Signature::new(2, 1)
                    );
                    e.with_info([(message, None)])
                })?;
                sig_data.extend_from_slice(&[sn.sig.args() as u8, sn.sig.outputs() as u8]);
            }
            // Discard unnecessary instructions and spans
            Some(Array::<u8>::new([operands.len(), 2], sig_data))
        } else {
            None
        };
        let formatted: Array<Boxed> = operands
            .iter()
            .map(|w| {
                let mut formatted = format_word(w, &self.asm.inputs);
                if let Word::Func(_) = &w.value
                    && formatted.starts_with('(')
                    && formatted.ends_with(')')
                {
                    formatted = formatted[1..formatted.len() - 1].to_string();
                }
                Boxed(formatted.trim().into())
            })
            .collect();

        let mut code: Option<String> = None;
        (|| -> UiuaResult {
            if let Some(index) = self.node_unbound_index(&mac.root.node) {
                let name = self.scope.names.all_iter().find_map(|(name, bind)| {
                    if bind.index == index {
                        Some(name)
                    } else {
                        None
                    }
                });
                let message = match (&mac_name, name) {
                    (Some(mac_name), Some(name)) => {
                        format!("{mac_name} references runtime binding `{name}`")
                    }
                    (Some(mac_name), None) => format!("{mac_name} references runtime binding"),
                    (None, Some(name)) => format!("macro references runtime binding `{name}`"),
                    (None, None) => "macro references runtime binding".into(),
                };
                return Err(self.error(modifier_span.clone(), message));
            }

            let span = self.add_span(modifier_span.clone());
            let env = &mut self.macro_env;
            swap(&mut env.asm, &mut self.asm);
            env.rt.call_stack.last_mut().unwrap().call_span = span;

            // Run the macro function
            if let Some(sigs) = op_sigs {
                env.push(sigs);
            }
            env.push(formatted);

            let enabled = env
                .rt
                .backend
                .set_output_enabled(self.pre_eval_mode != PreEvalMode::Lsp);

            let res = (|| -> UiuaResult {
                env.exec(mac.root)?;

                let val = env.pop("macro result")?;

                // Parse the macro output
                let strings = match val
                    .as_strings(env, "Code macro output must be a string or list of strings")
                {
                    Ok(strings) => strings,
                    Err(_) => val.representation().lines().map(Into::into).collect(),
                };
                let code = code.get_or_insert_with(String::new);
                for s in strings {
                    if code.chars().last().is_some_and(|c| !c.is_whitespace()) {
                        code.push(' ');
                    }
                    code.push_str(&s);
                }
                Ok(())
            })();

            if let Err(e) = res {
                self.errors.push(e);
            }

            env.rt.backend.set_output_enabled(enabled);

            swap(&mut env.asm, &mut self.asm);
            Ok(())
        })()
        .map_err(|e| e.trace_macro(mac_name.clone(), modifier_span.clone()))?;

        // Quote
        if let Some(code) = code {
            (self.code_meta.macro_expansions)
                .insert(full_span, (mac_name.clone(), code.clone(), None));
            self.suppress_diagnostics(|comp| {
                comp.macro_scope((*mac.names).clone(), None, |comp| {
                    comp.quote(&code, mac_name, &modifier_span)
                })
            })
        } else {
            Ok(Node::empty())
        }
    }
    fn node_unbound_index(&self, node: &Node) -> Option<usize> {
        match node {
            Node::Run(nodes) => nodes.iter().find_map(|node| self.node_unbound_index(node)),
            Node::CallGlobal(index, _)
                if (self.asm.bindings.get(*index))
                    .is_none_or(|binding| matches!(binding.kind, BindingKind::Const(None)))
                    && !self.macro_env.rt.unevaluated_constants.contains_key(index) =>
            {
                Some(*index)
            }
            Node::Call(func, _) => self.node_unbound_index(&self.asm[func]),
            Node::CustomInverse(cust, _) => cust
                .nodes()
                .find_map(|sn| self.node_unbound_index(&sn.node)),
            Node::Mod(_, ops, _) | Node::ImplMod(_, ops, _) => {
                ops.iter().find_map(|sn| self.node_unbound_index(&sn.node))
            }
            Node::Switch { branches, .. } => branches
                .iter()
                .find_map(|branch| self.node_unbound_index(&branch.node)),
            Node::Array { inner, .. } => self.node_unbound_index(inner),
            Node::NoInline(node) => self.node_unbound_index(node),
            Node::TrackCaller(sn) => self.node_unbound_index(&sn.node),
            _ => None,
        }
    }
    /// Expand a index macro
    fn expand_index_macro(
        &mut self,
        name: Option<Ident>,
        macro_words: &mut Vec<Sp<Word>>,
        operands: Vec<Sp<Word>>,
        subscript: SubNumOrVar,
        mut span: CodeSpan,
    ) -> UiuaResult<CodeSpan> {
        if let Some(last) = operands.last() {
            span.merge_with(last.span.clone());
        }
        let operands: Vec<Sp<Word>> = operands.into_iter().filter(|w| w.value.is_code()).collect();
        self.replace_placeholders(macro_words, &operands, subscript)?;
        // Format and store the expansion for the LSP
        let formatted = format_words(&*macro_words, &self.asm.inputs);
        (self.code_meta.macro_expansions).insert(span.clone(), (name, formatted, None));
        Ok(span)
    }
    fn replace_placeholders(
        &self,
        words: &mut Vec<Sp<Word>>,
        initial: &[Sp<Word>],
        subscript: SubNumOrVar,
    ) -> UiuaResult {
        let mut error = None;
        recurse_words_mut(words, &mut |word| match &mut word.value {
            Word::Placeholder(n) => {
                let n = n.unwrap_or(0);
                if let Some(replacement) = initial.get(n) {
                    *word = replacement.clone();
                } else {
                    error = Some(self.error(
                        word.span.clone(),
                        format!(
                            "Placeholder index {n} is out of bounds of {} operand{}",
                            initial.len(),
                            if initial.len() == 1 { "" } else { "s" }
                        ),
                    ))
                }
            }
            Word::PlaceholderN => {
                if let SubNumOrVar::Num(i) = subscript {
                    word.value = Word::Number(i.into(), i.to_string().replace('-', "¯"));
                }
            }
            Word::Subscripted(sub) => {
                if let Some(NumericSubscript::N(n @ SubNumOrVar::Var)) = &mut sub.script.value.num {
                    *n = subscript;
                }
            }
            Word::Ref(r, _) if r.name.value.contains('ₙ') => {
                if let SubNumOrVar::Num(n) = subscript {
                    r.name.value = (r.name.value.chars())
                        .map(|c| match c {
                            'ₙ' => n.to_string(),
                            c => c.to_string(),
                        })
                        .collect::<String>()
                        .into();
                }
            }
            _ => {}
        });
        words.retain(|word| !matches!(word.value, Word::Placeholder(_)));
        error.map_or(Ok(()), Err)
    }
    fn quote(&mut self, code: &str, name: Option<Ident>, span: &CodeSpan) -> UiuaResult<Node> {
        let src = InputSrc::Macro(span.clone().into());
        let (items, errors) = parse(code, src, &mut self.asm.inputs);
        if !errors.is_empty() {
            return Err(UiuaErrorKind::Parse(errors, self.asm.inputs.clone().into())
                .error()
                .trace_macro(name, span.clone()));
        }

        let root_node_len = self.asm.root.len();
        // Compile the generated items
        let temp_mode = self.pre_eval_mode.min(PreEvalMode::Line);
        let pre_eval_mod = replace(&mut self.pre_eval_mode, temp_mode);
        self.comptime_depth += 1;
        if self.comptime_depth > MAX_COMPTIME_DEPTH {
            return Err(self.error(span.clone(), "Compile-time evaluation recurs too deep"));
        }
        let errors_before = self.errors.len();
        let res = self
            .items(items, ItemCompMode::CodeMacro)
            .map_err(|e| e.trace_macro(name, span.clone()));
        let errors_after = self.errors.len();
        self.comptime_depth -= 1;
        self.pre_eval_mode = pre_eval_mod;
        // Extract generated root node
        if root_node_len >= self.asm.root.len() {
            return Ok(Node::empty());
        }
        let mut node = self.asm.root.split_off(root_node_len);
        res?;
        if errors_after > errors_before {
            node = Node::empty();
        }
        Ok(node)
    }
    fn do_comptime(
        &mut self,
        possesive: &str,
        operand: Sp<Word>,
        span: &CodeSpan,
    ) -> UiuaResult<Node> {
        let spandex = self.add_span(span.clone());
        Ok((self.do_comptime_vals(possesive, operand, span)?.0)
            .into_iter()
            .map(|val| Node::new_push(val, spandex))
            .collect())
    }
    fn do_comptime_vals(
        &mut self,
        possesive: &str,
        operand: Sp<Word>,
        span: &CodeSpan,
    ) -> UiuaResult<(Vec<Value>, Signature)> {
        let orig_spans_len = self.asm.spans.len();
        let sn = self.word_sig(operand)?;
        if sn.sig.args() > 0 {
            return Err(self.error(
                span.clone(),
                format!(
                    "{possesive} function must have no arguments, \
                    but its signature is {}",
                    sn.sig
                ),
            ));
        }
        if let Some(index) = self.node_unbound_index(&sn.node) {
            let name = (self.scope.names.visible_iter())
                .find_map(|(ident, bind)| (bind.index == index).then_some(ident));
            return Err(if let Some(name) = name {
                let name_span = self.asm.bindings[index].span.clone();
                self.error(
                    span.clone(),
                    format!("Compile-time evaluation references runtime binding `{name}`"),
                )
                .with_info([(
                    format!("`{name}` is bound at runtime"),
                    Some(name_span.into()),
                )])
            } else {
                self.error(
                    span.clone(),
                    "Compile-time evaluation references runtime binding",
                )
            });
        }
        let root = replace(&mut self.asm.root, sn.node);
        let res = self.macro_env.run_asm(take(&mut self.asm));
        self.asm = take(&mut self.macro_env.asm);
        let mut stack = self.macro_env.take_stack();
        let values = if let Err(e) = res {
            if self.errors.is_empty() {
                self.errors.push(e.with_info([(
                    "Compile-time evaluation failed".into(),
                    Some(span.clone().into()),
                )]));
            }
            vec![Value::default(); sn.sig.outputs()]
        } else {
            self.asm.spans.truncate(orig_spans_len);
            stack.reverse();
            stack.truncate(sn.sig.outputs());
            stack.reverse();
            stack
        };
        self.asm.root = root;
        fn validate(val: &Value) -> Option<String> {
            if val.meta.pointer.is_some() {
                Some(format!(
                    "Pointer {} cannot be a compile-time value",
                    val.grid_string(true)
                ))
            } else if val.meta.handle_kind.is_some() {
                Some(format!(
                    "Handle {} cannot be a compile-time value",
                    val.grid_string(true)
                ))
            } else if let Value::Box(arr) = val {
                arr.data.iter().find_map(|Boxed(val)| validate(val))
            } else {
                None
            }
        }
        for val in &values {
            if let Some(message) = validate(val) {
                self.add_error(span.clone(), message);
            }
        }
        Ok((values, sn.sig))
    }
    /// Run a function in a temporary scope with the given names.
    /// Newly created bindings will be added to the current scope after the function is run.
    fn macro_scope<T>(
        &mut self,
        names: ScopedBindings,
        mac_index: Option<MacroBind>,
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let orig_names = names.clone();
        // Create temp scope
        let temp_scope = Scope {
            kind: ScopeKind::Macro(mac_index),
            names,
            experimental: self.scope.experimental,
            experimental_error: self.scope.experimental_error,
            ..Default::default()
        };
        // Run function in temp scope
        self.higher_scopes
            .push(replace(&mut self.scope, temp_scope));
        let res = f(self);
        let mut replaced_scope = self.higher_scopes.pop().unwrap();
        // If temp scope has a new name, or if its binding index changed,
        // then it is a new binding and should be added to the current scope
        for (name, bind) in take(&mut self.scope.names).into_visible_iter() {
            if orig_names
                .get_last(&name)
                .is_none_or(|l| l.index != bind.index)
            {
                replaced_scope.names.insert(name, bind);
            }
        }
        self.scope = replaced_scope;
        res
    }
}

fn construct_extracted_monadic_modifier<T>(
    node_kind: fn(T, EcoVec<SigNode>, usize) -> Node,
    m: T,
    mut sn: SigNode,
    span: usize,
    comp: &Compiler,
) -> Node {
    if comp.in_fill || !sn.node.is_pure(&comp.asm) {
        return node_kind(m, eco_vec![sn], span);
    }
    let (node, extracted) = extract_node_pervasives(sn.node);
    if node.is_empty() {
        return extracted;
    }
    sn.node = node;
    let mut node = node_kind(m, eco_vec![sn], span);
    if !extracted.is_empty() {
        node.extend(extracted);
    }
    node
}

/// Extract a pervasive suffix from the node
fn extract_node_pervasives(mut node: Node) -> (Node, Node) {
    let mut split_index = node.len();
    loop {
        if split_index >= 1
            && matches!(
                node[split_index - 1],
                Node::Prim(prim, _) if prim.class() == PrimClass::MonadicPervasive
            )
        {
            split_index -= 1;
            continue;
        }
        if split_index >= 2
            && matches!(
                &node[split_index - 2..split_index],
                [Node::Push(val, _), Node::Prim(prim, _)]
                    if val.rank() == 0 && prim.class() == PrimClass::DyadicPervasive
            )
        {
            split_index -= 2;
            continue;
        }
        break;
    }
    let extracted = node.split_off(split_index);
    (node, extracted)
}
