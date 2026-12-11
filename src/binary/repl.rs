use std::sync::atomic::{AtomicBool, Ordering};

use colored::Color as TerminalColor;

use rustyline::{DefaultEditor, error::ReadlineError};
use uiua::{
    Color, Compiler, PreEvalMode, Primitive, SubscriptToken, Uiua, color_tokens_with_compiler,
    format::{FormatConfig, format_str},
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

pub fn color_prim(prim: Primitive, sub: Option<&SubscriptToken>) -> Option<TerminalColor> {
    terminal_color(Color::primitive(prim, sub))
}

fn terminal_color(color: Color) -> Option<TerminalColor> {
    if color == Color::Default {
        return None;
    }
    let [r, g, b] = color.rgb();
    Some(TerminalColor::TrueColor { r, g, b })
}

pub fn color_code(code: &str, compiler: &Compiler) -> String {
    let mut output = String::new();
    for (text, color) in color_tokens_with_compiler(code, compiler) {
        output.push_str(&color.on_terminal(&text).to_string());
    }
    output
}
