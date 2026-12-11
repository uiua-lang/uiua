use std::sync::atomic::{AtomicBool, Ordering};

use colored::{Color, Colorize};

use rustyline::{DefaultEditor, error::ReadlineError};
use uiua::{
    CodeSpan, Compiler, PreEvalMode, PrimClass, Primitive, SpanKind, Spans, SubscriptToken, Uiua,
    format::{FormatConfig, format_str},
    lsp::BindingDocsKind,
    print_stack,
};

pub static PRESSED_CTRL_C: AtomicBool = AtomicBool::new(false);

pub fn repl(
    mut env: Uiua,
    mut compiler: Compiler,
    color: bool,
    persist: bool,
    config: FormatConfig,
) {
    env = env.with_interrupt_hook(|| PRESSED_CTRL_C.swap(false, Ordering::Relaxed));
    compiler.pre_eval_mode(PreEvalMode::Line);
    println!(
        "Uiua {} (end with ctrl+C, type `help` for a list of commands)\n",
        env!("CARGO_PKG_VERSION")
    );
    let mut line_reader = DefaultEditor::new().expect("Failed to read from Stdin");
    loop {
        let mut code = match line_reader.readline("    ") {
            Ok(code) => {
                match code.trim() {
                    "help" => {
                        println!(
                            "\n\
                            clear - Clear the arguments \n\
                            exit  - Exit the repl \n\
                            help  - Show this message \n\
                            "
                        );
                        continue;
                    }
                    "clear" | "cls" => {
                        env.take_stack();
                        println!();
                        continue;
                    }
                    "exit" => break,
                    _ => {}
                }
                code
            }
            Err(ReadlineError::Eof | ReadlineError::Interrupted) => break,
            Err(_) => panic!("Failed to read from Stdin"),
        };
        while code.ends_with(r"\") {
            code.pop();
            code.push('\n');

            code.push_str(&match line_reader.readline("... ") {
                Ok(code) => code,
                Err(ReadlineError::Eof | ReadlineError::Interrupted) => break,
                Err(_) => panic!("Failed to read from Stdin"),
            });
        }
        if code.is_empty() {
            continue;
        }

        let did_format;
        match format_str(&code, &config) {
            Ok(formatted) => {
                did_format = code != formatted.output;
                code = formatted.output;
                _ = line_reader.add_history_entry(&code);
            }
            Err(e) => {
                _ = line_reader.add_history_entry(&code);
                eprintln!("{}", e.report());
                continue;
            }
        }

        let backup_comp = compiler.clone();
        let backup_stack = env.stack().to_vec();
        let res = compiler.load_str(&code).map(drop);
        if did_format {
            println!(
                "    {}",
                color_code(&code, &compiler)
                    .split("\n")
                    .collect::<Vec<_>>()
                    .join("\n    ")
            );
        }
        let res = res.and_then(|()| env.run_compiler(&mut compiler));

        match res {
            Ok(()) => {
                print_stack(env.stack(), color);
                if !persist {
                    env.take_stack();
                }
            }
            Err(e) => {
                compiler = backup_comp;
                env.take_stack();
                for val in backup_stack {
                    env.push(val);
                }
                eprintln!("{}", e.report());
                print_stack(env.stack(), color);
            }
        }
        compiler.assembly_mut().root.clear();
    }
}

const NOADIC: Color = Color::Red;
const MONADIC: Color = Color::Green;
const DYADIC: Color = Color::Blue;
const MONADIC_MOD: Color = Color::Yellow;
const DYADIC_MOD: Color = Color::Magenta;

pub fn color_prim(prim: Primitive, sub: Option<&SubscriptToken>) -> Option<Color> {
    match prim.class() {
        PrimClass::Arguments | PrimClass::Debug if prim.modifier_args().is_none() => None,
        PrimClass::Constant => None,
        _ => {
            if let Some(margs) = prim.modifier_args() {
                Some(color_mod(margs))
            } else {
                match prim
                    .subscript_sig(sub)
                    .map(|sig| sig.args())
                    .or(prim.args())
                {
                    Some(n) => color_func(n),
                    _ => None,
                }
            }
        }
    }
}

fn color_func(args: usize) -> Option<Color> {
    match args {
        0 => Some(NOADIC),
        1 => Some(MONADIC),
        2 => Some(DYADIC),
        _ => None,
    }
}

fn color_mod(margs: usize) -> Color {
    if margs == 1 { MONADIC_MOD } else { DYADIC_MOD }
}

pub fn color_code(code: &str, compiler: &Compiler) -> String {
    let mut colored = String::new();
    let spans = Spans::with_compiler(code, compiler);

    let mut prev: Option<CodeSpan> = None;
    for span in spans.spans {
        if let Some(prev) = prev
            && prev.end.byte_pos < span.span.start.byte_pos
        {
            colored.push_str(&code[prev.end.byte_pos as usize..span.span.start.byte_pos as usize]);
        }
        let color = match span.value {
            SpanKind::Primitive(prim, sig) => color_prim(prim, sig.as_ref()),
            SpanKind::Ident {
                docs: Some(docs), ..
            } => match docs.kind {
                BindingDocsKind::Function { sig, .. } => match sig.args() {
                    0 => Some(NOADIC),
                    1 => Some(MONADIC),
                    2 => Some(DYADIC),
                    _ => None,
                },
                BindingDocsKind::Modifier(margs) => Some(match margs {
                    1 => MONADIC_MOD,
                    _ => DYADIC_MOD,
                }),
                _ => None,
            },
            SpanKind::String | SpanKind::ImportSrc(_) => Some(Color::Cyan),
            SpanKind::Number | SpanKind::Subscript(None, _) => Some(Color::TrueColor {
                r: 235,
                g: 136,
                b: 68,
            }),
            SpanKind::Subscript(Some(prim), n) => color_prim(prim, n.as_ref()),
            SpanKind::Comment
            | SpanKind::OutputComment
            | SpanKind::TypeSigComment
            | SpanKind::Strand => Some(Color::BrightBlack),
            SpanKind::MacroDelim(margs) => Some(color_mod(margs)),
            SpanKind::Ident { .. }
            | SpanKind::Label
            | SpanKind::Signature
            | SpanKind::Whitespace
            | SpanKind::Placeholder(_)
            | SpanKind::PlaceholderN
            | SpanKind::Delimiter
            | SpanKind::LexOrder
            | SpanKind::FuncDelim(..)
            | SpanKind::Obverse(_)
            | SpanKind::PrimArgs(_) => None,
        };
        span.span.as_str(&spans.inputs, |s| {
            colored.push_str(&if let Some(color) = color {
                s.color(color).to_string()
            } else {
                s.to_string()
            });
        });
        prev = Some(span.span);
    }
    colored
}
