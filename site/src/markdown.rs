use std::{borrow::Cow, cell::Cell, fmt::Display};

use comrak::{
    Options,
    nodes::{AstNode, ListType, NodeValue},
    options::Extension,
    *,
};
use leptos::prelude::*;
use leptos_router::components::*;
use uiua::{EXAMPLE_UA, Inputs, Primitive, Token};
use uiua_editor::{Editor, backend::fetch, lang, replace_lang_name, utils::ChallengeDef};

use crate::{Hd, Hd3, NotFound, Prim, ScrollToHash, examples::logo};

#[component]
#[allow(unused_braces)]
pub fn Markdown<S: Into<String>>(src: S) -> impl IntoView {
    view!(<Fetch src={src.into()} f=markdown_view/>)
}

#[component]
pub fn Fetch<S, F>(src: S, f: F) -> impl IntoView
where
    S: Into<String>,
    F: Fn(&str) -> AnyView + Send + 'static,
{
    let src = src.into();
    let (src, _) = signal(src);
    let once = LocalResource::new(move || async move { fetch(&src.get_untracked()).await });
    view! {{
        move || match once.get() {
            Some(Ok(text)) if text.starts_with("<!DOCTYPE html>") => view!(<NotFound/>).into_any(),
            Some(Err(_)) => view!(<NotFound/>).into_any(),
            Some(Ok(text)) => view!(<ScrollToHash/>{f(&text)}).into_any(),
            None => view! {<h3 class="running-text">"Loading..."</h3>}.into_any(),
        }
    }}
}

fn options() -> Options<'static> {
    Options {
        extension: Extension {
            table: true,
            strikethrough: true,
            ..Default::default()
        },
        ..Default::default()
    }
}

pub fn markdown_view(text: &str) -> AnyView {
    markdown_view_impl(text, true)
}

fn markdown_view_impl(text: &str, make_paragraph: bool) -> AnyView {
    let arena = Arena::new();
    let text = text
        .replace("`` ` ``", "<code backtick>")
        .replace("```", "<code block delim>")
        .replace("``", "` `")
        .replace("<code block delim>", "```")
        .replace("<code backtick>", "`` ` ``");
    let root = parse_document(&arena, &text, &options());
    let mut state = State {
        make_paragraph,
        ..Default::default()
    };
    let body = node_view(root, &mut state);
    if make_paragraph {
        view! {
            <div class="markdown-page">
                <div class="markdown-content">{body}</div>
                <TableOfContents headings=state.headings/>
            </div>
        }
        .into_any()
    } else {
        body
    }
}

#[cfg(test)]
pub fn markdown_html(text: &str) -> String {
    let arena = Arena::new();
    let text = text
        .replace("```", "<code block delim>")
        .replace("``", "` `")
        .replace("<code block delim>", "```");
    let root = parse_document(&arena, &text, &options());
    let body = format!(r#"<body><div id=top>{}</div></body>"#, node_html(root));
    let head = r#"
        <meta charset="utf-8">
        <meta name="viewport" content="width=device-width, initial-scale=1">
        <link rel="stylesheet" href="https://uiua.org/styles.css">
    "#;
    format!("<!DOCTYPE html><html><head>{head}</head>{body}</html>")
}

struct State {
    next_chal_num: usize,
    make_paragraph: bool,
    headings: Vec<TocHeading>,
}

impl Default for State {
    fn default() -> Self {
        State {
            next_chal_num: 1,
            make_paragraph: true,
            headings: Vec::new(),
        }
    }
}

struct TocHeading {
    id: String,
    content: AnyView,
    level: u8,
}

#[component]
fn TableOfContents(headings: Vec<TocHeading>) -> impl IntoView {
    view! {
        {(!headings.is_empty()).then(|| view! {
            <nav class="markdown-toc" aria-label="Table of contents">
                <div class="markdown-toc-links">
                    <ul>{headings.into_iter().map(|heading| view! {
                        <li class=format!("markdown-toc-level-{}", heading.level)>
                            <a href=format!("#{}", heading.id)>{heading.content}</a>
                        </li>
                    }).collect::<Vec<_>>()}</ul>
                </div>
            </nav>
        })}
    }
}

fn maybe_code<T: Display>(val: Option<T>) -> impl IntoView {
    if let Some(val) = val {
        view! {  <code>{ val.to_string() }</code> }.into_any()
    } else {
        view! {  "" }.into_any()
    }
}

fn node_view<'a>(node: &'a AstNode<'a>, state: &mut State) -> AnyView {
    let children: Vec<_> = node.children().map(|node| node_view(node, state)).collect();
    match &node.data.borrow().value {
        NodeValue::Text(text) => {
            if let Some(text) = text
                .strip_prefix('[')
                .and_then(|text| text.strip_suffix(']'))
                && let Some(prim) = Primitive::from_name(text)
            {
                return view!(<Prim prim=prim/>).into_any();
            }
            let mut text = Cow::Borrowed(&**text);
            if replace_lang_name() && text.contains("Uiua") {
                text = Cow::Owned(text.replace("Uiua", lang()))
            }
            if text.contains("UIUA_VERSION") {
                text = Cow::Owned(text.replace("UIUA_VERSION", uiua::VERSION));
            }
            text.into_owned().into_any()
        }
        NodeValue::Heading(heading) => {
            let id = all_text(node)
                .chars()
                .flat_map(|c| if c.is_ascii() { c } else { ' ' }.to_lowercase())
                .collect::<String>()
                .replace("  ", " ")
                .replace(' ', "-");
            if heading.level <= 3 {
                let content: Vec<_> = node.children().map(|node| node_view(node, state)).collect();
                state.headings.push(TocHeading {
                    id: id.clone(),
                    content: content.into_any(),
                    level: heading.level,
                });
            }
            match heading.level {
                0 | 1 => view!(<h1 id=id>{children}</h1>).into_any(),
                2 => {
                    if id.is_empty() {
                        view!(<h2 id=id>{children}</h2>).into_any()
                    } else {
                        view!(<Hd id={&id}>{children}</Hd>).into_any()
                    }
                }
                3 => {
                    if id.is_empty() {
                        view!(<h3 id=id>{children}</h3>).into_any()
                    } else {
                        view!(<Hd3 id={&id}>{children}</Hd3>).into_any()
                    }
                }
                4 => view!(<h4 id=id>{children}</h4>).into_any(),
                5 => view!(<h5 id=id>{children}</h5>).into_any(),
                _ => view!(<h6 id=id>{children}</h6>).into_any(),
            }
        }
        NodeValue::List(list) => match list.list_type {
            ListType::Bullet => view!(<ul>{children}</ul>).into_any(),
            ListType::Ordered => view!(<ol>{children}</ol>).into_any(),
        },
        NodeValue::Item(_) => view!(<li>{children}</li>).into_any(),
        NodeValue::Paragraph => {
            if state.make_paragraph {
                view!(<p>{children}</p>).into_any()
            } else {
                children.into_any()
            }
        }
        NodeValue::Code(code) => {
            // Special cases
            match code.literal.as_str() {
                "EXAMPLE.UA" => return view!(<Editor example=EXAMPLE_UA/>).into_any(),
                "END OF TUTORIAL LIST" => {
                    return view! {
                        <ul>
                            <li><A href="/docs#functions">"The list of all functions"</A></li>
                            <li><A href="/docs#other-tutorials">
                                "Other tutorials about more specific topics"
                            </A></li>
                            <li><A href="/docs#other-docs">"Other language topics"</A></li>
                            <li>"The online "<A href="/pad">"pad"</A>" for writing longer code"</li>
                        </ul>
                    }
                    .into_any();
                }
                "MATH TABLES" => {
                    use Primitive::*;
                    fn primitive_rows(
                        prims: impl IntoIterator<Item = Primitive>,
                        alias: bool,
                    ) -> Vec<impl IntoView> {
                        prims
                            .into_iter()
                            .map(|p| {
                                let alias = if alias {
                                    p.aliases().iter().find(|a| a.len() == 2).map(|&a| a.into())
                                } else {
                                    p.ascii().map(|s| s.to_string()).or_else(|| {
                                        p.glyph().filter(|c| c.is_ascii()).map(|c| c.to_string())
                                    })
                                };
                                view! {
                                    <tr>
                                        <td><Prim prim=p/></td>
                                        <td>{maybe_code(alias)}</td>
                                        <td>{view!(<code>{p.args()}</code>)}</td>
                                    </tr>
                                }
                            })
                            .collect()
                    }
                    let math_table = primitive_rows(
                        [
                            Add, Sub, Mul, Div, Modulo, Pow, Neg, Abs, Sqrt, Sign, Sin, Atan,
                        ],
                        false,
                    );
                    let comp_table = primitive_rows(
                        [Eq, Ne, Lt, Gt, Le, Ge, Min, Max, Floor, Ceil, Round],
                        true,
                    );
                    return view!(<div id="ascii-glyphs">
                        <table class="bordered-table">
                            <tr>
                                <th>"Function"</th>
                                <th>"ASCII"</th>
                                <th>"Args"</th>
                            </tr>
                            {math_table}
                        </table>
                        <table class="bordered-table">
                            <tr>
                                <th>"Function"</th>
                                <th>"Alias"</th>
                                <th>"Args"</th>
                            </tr>
                            {comp_table}
                        </table>
                    </div>)
                    .into_any();
                }
                "ARG MODIFIER TABLE" => {
                    return view!(<table class="bordered-table header-centered-table">
                        <tr>
                            <td colspan="2">"Keep __ argument"</td>
                            <th></th>
                            <th></th>
                        </tr>
                        <tr>
                            <th>"the first"</th>
                            <th>"the last"</th>
                            <th>"every"</th>
                            <th></th>
                            <th></th>
                        </tr>
                        <tr>
                            <td><Prim prim=Primitive::On/></td>
                            <td><Prim prim=Primitive::With/></td>
                            <td><Prim prim=Primitive::Above/>"🧪"</td>
                            <th>"above"</th>
                            <td rowspan="2">"__ the outputs"</td>
                        </tr>
                        <tr>
                            <td><Prim prim=Primitive::Off/></td>
                            <td><Prim prim=Primitive::By/></td>
                            <td><Prim prim=Primitive::Below/></td>
                            <th>"below"</th>
                        </tr>
                    </table>)
                    .into_any();
                }
                "<dropdown>" => return view!(<code>"⌵"</code>).into_any(),
                "\\" => return view!(<code>"\\"</code>).into_any(),
                lit => {
                    if let Some(mut kala) = lit.strip_prefix("kala ") {
                        let mut flip = "float:right";
                        if let Some(k) = kala.strip_suffix(" flip") {
                            flip = "transform: scaleX(-1); float:left;";
                            kala = k;
                        }
                        return view!(<img
                            src=format!("/assets/kala/{kala}.png")
                            style=format!("width:min(15em,40%);margin-right:1em;{flip}")
                        />)
                        .into_any();
                    }
                    for (prefix, class) in [
                        ("monadic mod", "monadic-modifier"),
                        ("dyadic mod", "dyadic-modifier"),
                        ("noadic", "noadic-function"),
                        ("monadic", "monadic-function"),
                        ("dyadic", "dyadic-function"),
                        ("triadic", "triadic-function"),
                        ("tetradic", "tetradic-function"),
                        ("number", "number-literal"),
                        ("character", "string-literal-span"),
                    ] {
                        if let Some(mut text) = lit.strip_prefix(prefix) {
                            text = text.trim();
                            if text.is_empty() {
                                text = prefix.split_whitespace().next().unwrap();
                            }
                            let text = text.to_string();
                            return view!(<span class=class>{text}</span>).into_any();
                        }
                    }
                }
            }

            // Normal case
            let mut lit = code.literal.clone();
            if lit.contains("<backtick>") {
                lit = lit.replace("<backtick>", "`");
            }
            if lit.contains("UIUA_VERSION") {
                lit = lit.replace("UIUA_VERSION", uiua::VERSION);
            }
            let mut inputs = Inputs::default();
            let (tokens, errors, _) = uiua::lex(&lit, (), &mut inputs);
            if errors.is_empty() && lit != "---" {
                let mut frags = Vec::new();
                for token in tokens {
                    let text = token.span.as_str(&inputs, |s| s.to_string());
                    match token.value {
                        Token::Glyph(prim)
                            if !prim.is_deprecated()
                                && (prim.name() == text
                                    || prim.glyph().is_some_and(|c| c.to_string() == text)) =>
                        {
                            frags.push(view!(<Prim prim=prim glyph_only=true/>).into_any())
                        }
                        Token::Subscr(sub) if !(text.contains(',') || text.contains("__")) => {
                            frags.push(view!(<code>{sub.to_string()}</code>).into_any())
                        }
                        _ => {
                            frags = vec![view!(<code>{lit.clone()}</code>).into_any()];
                            break;
                        }
                    }
                }
                view!(<span>{frags}</span>).into_any()
            } else {
                view!(<code>{code.literal.clone()}</code>).into_any()
            }
        }
        NodeValue::Link(link) => {
            let text = leaf_text(node).unwrap_or_default();
            let name = text
                .rsplit_once(' ')
                .map(|(a, b)| {
                    if a.chars().count() > b.chars().count() {
                        a
                    } else {
                        b
                    }
                })
                .unwrap_or(&text);
            if let Some(prim) = Primitive::from_name(name).or_else(|| Primitive::from_name(&text)) {
                view!(<Prim prim=prim/>).into_any()
            } else {
                if name.chars().count() == 1
                    && let Some(prim) = Primitive::from_glyph(name.chars().next().unwrap())
                {
                    return view!(<Prim prim=prim glyph_only=true/>).into_any();
                }
                view!(<a href={&link.url} title={&link.title}>{children}</a>).into_any()
            }
        }
        NodeValue::Emph => view!(<em>{children}</em>).into_any(),
        NodeValue::Strong => view!(<strong>{children}</strong>).into_any(),
        NodeValue::Strikethrough => view!(<del>{children}</del>).into_any(),
        NodeValue::LineBreak => view!(<br/>).into_any(),
        NodeValue::CodeBlock(block) => {
            let lit = block.literal.trim_end_matches("\n");
            if lit.trim() == "LOGO" {
                view!(<Editor example=logo()/>).into_any()
            } else if block.info.starts_with("uiua")
                || block.info.is_empty()
                    && uiua::parse(lit, (), &mut Default::default()).1.is_empty()
            {
                let mut help: &[_] = &[];
                let hlp;
                if let Some(pos) = block.info.find("help(") {
                    let text = block.info[pos + "help(".len()..].trim_end_matches(')');
                    hlp = ["", text];
                    help = &hlp;
                }
                let kala = (block.info.split_whitespace())
                    .skip_while(|&w| w != "kala")
                    .nth(1)
                    .unwrap_or_default();
                let no_run = (block.info.split_whitespace()).any(|w| w == "norun");
                let (code, hidden) = match lit.trim_end().split_once("\n# ^^^ HIDDEN ^^^\n") {
                    Some((h, c)) => (c.strip_prefix('\n').unwrap_or(c), h.trim_end()),
                    None => (lit, ""),
                };
                let format_hint = block.info.contains("format_hint");
                view!(<Editor example=code hidden=hidden help=help kala=kala no_run=no_run format_hint=format_hint/>)
                    .into_any()
            } else if block.info.starts_with("challenge") {
                let mut lines = lit.lines().map(|s| s.to_string());
                let prompt = markdown_view_impl(&lines.next().unwrap_or_default(), false);
                let answer = lines.next().unwrap_or_default();
                let best_answer = lines.next().unwrap_or_default();
                let example = lines.next().unwrap_or_default();
                let tests: Vec<_> = lines.collect();
                let flip = block.info.contains("flip");
                let default = if let Some(i) = block.info.rfind("default:") {
                    block.info[i + "default:".len()..].trim_start()
                } else {
                    ""
                };
                let number = state.next_chal_num;
                state.next_chal_num += 1;
                let def = ChallengeDef {
                    example,
                    intended_answer: answer,
                    best_answer: (!best_answer.is_empty()).then_some(best_answer),
                    tests,
                    flip,
                    did_init_run: Cell::new(false),
                };
                view! {
                    <div class="challenge">
                        <h3>"Challenge "{number}</h3>
                        <p>"Write a program that "<strong>{prompt}</strong>"."</p>
                        <Editor challenge=def example=default/>
                    </div>
                }
                .into_any()
            } else {
                view!(<code class="code-block">{lit.to_string()}</code>).into_any()
            }
        }
        NodeValue::ThematicBreak => view!(<hr/>).into_any(),
        NodeValue::Image(image) => {
            let mut class = "";
            let mut alt = leaf_text(node).unwrap_or_default();
            if let Some(a) = alt.strip_suffix("(invert)") {
                alt = a.trim_end().into();
                class = "image-visibility";
            }
            let class = format!("{class} markdown-image");
            let mut size = String::new();
            if let Some(a) = alt.strip_suffix('%')
                && let Some((a, last)) = a.rsplit_once(' ')
            {
                if let Ok(s) = last.parse::<u16>() {
                    size = format!("max-width: {s}%");
                }
                alt = a.into();
            }
            view!(<img src={&image.url} alt={alt.clone()} title=alt class=class style=size/>)
                .into_any()
        }
        NodeValue::Table(_) => view!(<table class="bordered-table">{children}</table>).into_any(),
        &NodeValue::TableRow(is_header) => {
            let items = children.into_iter();
            let cells: Vec<_> = if is_header {
                items.map(|c| view!(<th>{c}</th>).into_any()).collect()
            } else {
                items.map(|c| view!(<td>{c}</td>).into_any()).collect()
            };
            view!(<tr>{cells}</tr>).into_any()
        }
        _ => children.into_any(),
    }
}

#[cfg(test)]
fn node_html<'a>(node: &'a AstNode<'a>) -> String {
    use uiua::{Compiler, PrimDoc, SafeSys, Uiua, UiuaErrorKind, Value};
    use uiua_editor::prim_class;

    use crate::prim_html;

    let mut children_iter = node.children().map(node_html);
    let mut children = || children_iter.by_ref().collect::<String>();
    match &node.data.borrow().value {
        NodeValue::Text(text) => {
            if let Some(text) = text
                .strip_prefix('[')
                .and_then(|text| text.strip_suffix(']'))
                && let Some(prim) = Primitive::from_name(text)
            {
                return format!("{prim:?}");
            }
            text.to_string()
        }
        NodeValue::Heading(heading) => {
            let id = all_text(node).to_lowercase().replace(' ', "-");
            format!(
                "<h{} id={id:?}>{}</h{}>",
                heading.level,
                children(),
                heading.level
            )
        }
        NodeValue::List(list) => match list.list_type {
            ListType::Bullet => format!("<ul>{}</ul>", children()),
            ListType::Ordered => format!("<ol>{}</ol>", children()),
        },
        NodeValue::Item(_) => format!("<li>{}</li>", children()),
        NodeValue::Paragraph => format!("<p>{}</p>", children()),
        NodeValue::Code(code) => {
            let mut inputs = Inputs::default();
            let (tokens, errors, _) = uiua::lex(&code.literal, (), &mut inputs);
            if errors.is_empty() && code.literal != "---" {
                let mut s = "<code>".to_string();
                for token in tokens {
                    let text = token.span.as_str(&inputs, |s| s.to_string());
                    match token.value {
                        Token::Glyph(prim)
                            if !prim.is_deprecated()
                                && (prim.name() == text
                                    || prim.glyph().is_some_and(|c| c.to_string() == text)) =>
                        {
                            s.push_str(&prim_html(prim, true, false))
                        }
                        Token::Subscr(sub) if !(text.contains(',') || text.contains("__")) => {
                            s.push_str(&format!("<code>{sub}</code>"))
                        }
                        _ => return format!("<code>{}</code>", code.literal),
                    }
                }
                s.push_str("</code>");
                s
            } else {
                format!("<code>{}</code>", code.literal)
            }
        }
        NodeValue::Link(link) => {
            let text = leaf_text(node).unwrap_or_default();
            let name = text
                .rsplit_once(' ')
                .map(|(a, b)| {
                    if a.chars().count() > b.chars().count() {
                        a
                    } else {
                        b
                    }
                })
                .unwrap_or(&text);
            if let Some(prim) = Primitive::from_name(name).or_else(|| Primitive::from_name(&text)) {
                let symbol_class = format!("prim-glyph {}", prim_class(prim));
                let symbol = prim.to_string();
                let name = if symbol != prim.name() {
                    format!(" {}", prim.name())
                } else {
                    "".to_string()
                };
                format!(
                    r#"<a
                        href="https://uiua.org/docs/{}"
                        data-title={:?}
                        class="prim_code_a"
                        style="text-decoration: none;">
                        <code><span class={symbol_class:?}>{symbol}</span>{name}</code>
                    </a>"#,
                    prim.name(),
                    PrimDoc::from(prim).short_text()
                )
            } else {
                format!(
                    "<a href={:?} data-title={}>{}</a>",
                    link.url, link.title, text
                )
            }
        }
        NodeValue::Emph => format!("<em>{}</em>", children()),
        NodeValue::Strong => format!("<strong>{}</strong>", children()),
        NodeValue::Strikethrough => format!("<del>{}</del>", children()),
        NodeValue::LineBreak => "<br/>".into(),
        NodeValue::CodeBlock(block) => {
            let mut lines: Vec<String> = if block.literal.trim() == "LOGO" {
                logo()
            } else {
                block.literal.as_str()
            }
            .lines()
            .map(Into::into)
            .collect();
            let max_len = lines
                .iter()
                .map(|s| {
                    s.chars()
                        .position(|c| c == '#')
                        .map(|i| i + 1)
                        .unwrap_or_else(|| s.chars().count() + 2)
                })
                .max()
                .unwrap_or(0);
            let mut comp = Compiler::with_backend(SafeSys::new());
            let mut env = Uiua::default();
            for line in &mut lines {
                let line_len = line.chars().count();
                if line_len < max_len {
                    line.push_str(&" ".repeat(max_len - line_len));
                }
                match comp.load_str(line).and_then(|comp| env.run_compiler(comp)) {
                    Ok(_) => {
                        let values = env.take_stack();
                        if !values.is_empty() && !values.iter().any(|v| v.shape.elements() > 200) {
                            let formatted: Vec<String> = values.iter().map(Value::show).collect();
                            if formatted.iter().any(|s| s.contains('\n')) {
                                line.push('\n');
                                for formatted in formatted {
                                    for fline in formatted.lines() {
                                        line.push_str(&format!("\n# {fline}"));
                                    }
                                }
                            } else {
                                line.push('#');
                                for formatted in formatted.into_iter().rev() {
                                    line.push(' ');
                                    line.push_str(&formatted);
                                }
                            }
                        }
                    }
                    Err(e)
                        if matches!(*e.kind, UiuaErrorKind::Parse(..))
                            || e.to_string().contains("git modules")
                            || e.to_string().contains("was empty") =>
                    {
                        break;
                    }
                    Err(e) => line.push_str(&format!("# {e}")),
                }
            }
            let text = lines.join("\n");
            format!("<code class=\"code-block\">{text}</code>")
        }
        NodeValue::ThematicBreak => "<hr/>".into(),
        NodeValue::Image(image) => {
            let mut class = "";
            let mut alt = leaf_text(node).unwrap_or_default();
            if let Some(a) = alt.strip_suffix("(invert)") {
                alt = a.trim_end().into();
                class = "image-visibility";
            }
            format!(
                r#"<img src="{}" alt="{alt}" title="{alt}" class="{class} markdown-image"/>"#,
                image.url
            )
        }
        NodeValue::Table(_) => format!(r#"<table class="bordered-table">{}</table>"#, children()),
        &NodeValue::TableRow(is_header) => {
            let tag = if is_header { "th" } else { "td" };
            children_iter
                .map(|s| format!("<{tag}>{s}</{tag}>"))
                .collect()
        }
        _ => children(),
    }
}

fn leaf_text<'a>(node: &'a AstNode<'a>) -> Option<String> {
    match &node.data.borrow().value {
        NodeValue::Text(text) => Some(text.to_string()),
        NodeValue::Code(code) => Some(code.literal.clone()),
        _ => node.first_child().and_then(leaf_text),
    }
}

fn all_text<'a>(node: &'a AstNode<'a>) -> String {
    let mut text = String::new();
    for child in node.children() {
        match &child.data.borrow().value {
            NodeValue::Text(s) => text.push_str(s),
            NodeValue::Code(code) => text.push_str(&code.literal),
            _ => text.push_str(&all_text(child)),
        }
    }
    text
}

#[cfg(test)]
#[test]
fn text_code_blocks() {
    use std::path::PathBuf;

    use uiua_editor::backend::WebBackend;

    // Collect text file paths
    let mut file_paths = Vec::new();
    let mut to_search = vec![PathBuf::from("text")];
    while let Some(path) = to_search.pop() {
        for entry in std::fs::read_dir(path).unwrap() {
            let path = entry.unwrap().path();
            if path.is_file() {
                file_paths.push(path);
            } else {
                to_search.push(path);
            }
        }
    }

    #[derive(Debug)]
    enum Expect {
        Success,
        Error,
        Diagnostic,
    }

    for path in file_paths {
        eprintln!("Testing code blocks in {:?}", path.display());
        let text = std::fs::read_to_string(path).unwrap();
        let arena = Arena::new();
        let text = text
            .replace("```", "<code block delim>")
            .replace("``", "` `")
            .replace("<code block delim>", "```");
        let root = parse_document(&arena, &text, &Options::default());

        fn text_code_blocks<'a>(node: &'a AstNode<'a>) -> Vec<(String, Expect)> {
            let mut blocks = Vec::new();
            for child in node.children() {
                match &child.data.borrow().value {
                    NodeValue::CodeBlock(block) if block.info.contains("uiua") => {
                        if block.info.contains("not uiua") {
                            continue;
                        }
                        let expect = if block.info.contains("should fail") {
                            Expect::Error
                        } else if block.info.contains("should diag") {
                            Expect::Diagnostic
                        } else {
                            Expect::Success
                        };
                        let literal = if block.literal.trim() == "LOGO" {
                            logo()
                        } else {
                            block.literal.as_str()
                        };
                        blocks.push((literal.into(), expect))
                    }
                    _ => blocks.extend(text_code_blocks(child)),
                }
            }
            blocks
        }

        for (block, expect) in text_code_blocks(root) {
            if block.contains("~ \"git:") {
                continue;
            }
            eprintln!("Code block:\n{block}");
            let mut comp = uiua::Compiler::with_backend(WebBackend::default());
            let mut env = uiua::Uiua::with_backend(WebBackend::default());
            let res = comp
                .load_str(&block)
                .and_then(|comp| env.run_compiler(comp));
            let diags = comp.take_diagnostics();
            match (res, expect) {
                (Ok(_), Expect::Success) if diags.is_empty() => {}
                (Ok(_), Expect::Diagnostic) if !diags.is_empty() => {}
                (Err(_), Expect::Error) => {}
                (res, exp) => {
                    let (report, found) = (res.err().map(|e| (Some(e.report()), Expect::Error)))
                        .or_else(|| {
                            (diags.into_iter().next())
                                .map(|d| (Some(d.report()), Expect::Diagnostic))
                        })
                        .unwrap_or((None, Expect::Success));
                    if let Some(report) = report {
                        panic!("\nExpected {exp:?}, but got {found:?}\n{block}\n{report}")
                    } else {
                        panic!("\nExpected {exp:?}, but got {found:?}\n{block}")
                    }
                }
            }
        }
    }
}
