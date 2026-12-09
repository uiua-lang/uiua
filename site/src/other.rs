use leptos::prelude::*;
use leptos_meta::*;
use leptos_router::components::*;
use uiua::{CONSTANTS, ConstClass, PrimComponent, Primitive};
use uiua_editor::{Editor, lang};

use crate::{
    Const, Hd, Prim, Prims, markdown::markdown_view, primitive::doc_line_fragments_to_view,
};

#[component]
pub fn Constants() -> impl IntoView {
    use ConstClass::*;
    use Primitive::*;
    let class_cols = [
        vec![Math, External, Time, Color, Flags],
        vec![Types, Media, Spatial, System, Fun],
    ];
    let cols = class_cols.map(|col_classes| {
        let mut tables = Vec::new();
        for class in col_classes {
            let mut rows = Vec::new();
            for con in CONSTANTS.iter().filter(|con| con.class == class) {
                let style = if con.is_deprecated() {
                    "text-decoration: line-through;"
                } else {
                    ""
                };
                let view = view!(<tr>
                    <td><div style=style><Const con=con/></div></td>
                    <td><div class="const-desc">{
                        doc_line_fragments_to_view(&con.doc_frags())
                    }</div></td>
                </tr>)
                .into_any();
                rows.push(view);
            }
            tables.push(view!(
                <h3>{format!("{class:?}")}</h3>
                <table id={format!("{class:?}")} class="bordered-table" style="width: 100%">{ rows }</table>
            ));
        }
        view!(<div>{tables}</div>)
    });
    view! {
        <Title text=format!("Constants - {} Docs", lang())/>
        <h1>"Constants"</h1>
        <p>"These constants are available in every scope. However, unlike formattable constants like "<Prim prim=Pi/>", these constants can be shadowed within a scope."</p>
        <Editor example="e\ne ← 5\ne"/>
        <br/>
        <div>
        <div class="features">{ cols }</div>
        </div>
    }
}

#[component]
pub fn Changelog() -> impl IntoView {
    view! {
        <Title text=format!("Changelog - {} Docs", lang())/>
        { markdown_view(include_str!("../../changelog.md")) }
    }
}

#[component]
pub fn Combinators() -> impl IntoView {
    use Primitive::*;
    let combinators = [
        (
            view!(<Prim prim=Identity/>).into_any(),
            ("∘", 1, "I", "Identity"),
        ),
        (
            view!(<Prims prims=[Dip, Pop]/>).into_any(),
            ("⊙◌", 2, "K", "Kestrel"),
        ),
        (
            view!(<Prims prims=[Pop]/>" or "<Prims prims=[Gap, Identity]/>).into_any(),
            ("◌\n⋅∘", 2, "KI", "Kite"),
        ),
        (
            view!(<Prim prim=Slf/>).into_any(),
            ("˙⊂", 1, "W", "Warbler"),
        ),
        (
            view!(<Prim prim=Backward/>).into_any(),
            ("˜⊂", 2, "C", "Cardinal"),
        ),
        (().into_any(), ("□⊣", 1, "B", "Bluebird")),
        (().into_any(), ("⇌⊂", 2, "B1", "Blackbird")),
        (
            view!(<Prim prim=On/>).into_any(),
            ("⊂⟜¯", 1, "S", "Starling"),
        ),
        (
            view!(<Prim prim=By/>).into_any(),
            ("≍⊸⇌", 1, "Σ", "Violet Starling"),
        ),
        (view!(<Prim prim=Dip/>).into_any(), ("⊟⊙⇌", 2, "D", "Dove")),
        (().into_any(), ("⊟⇌", 2, "Δ", "Zebra Dove")),
        (
            view!(<Prim prim=Fork/>).into_any(),
            ("⊟⊃¯⇌", 1, "Φ", "Phoenix"),
        ),
        (view!(<Prim prim=Both/>).into_any(), ("⊂∩□", 2, "Ψ", "Psi")),
        (
            view!(<Prim prim=Bracket/>).into_any(),
            ("⊟⊓¯⇌", 2, "D2", "Dovekie"),
        ),
        (
            view!(<Prim prim=On/>).into_any(),
            ("⊟⟜+", 2, "N", "Eastern Nicator"),
        ),
        (
            view!(<Prim prim=By/>).into_any(),
            ("⊟⊸+", 2, "ν", "Western Nicator"),
        ),
        (view!(<Prim prim=Dip/>).into_any(), ("⊟⊙+", 3, "E", "Eagle")),
        (().into_any(), ("⊟+", 3, "ε", "Golden Eagle")),
        (
            view!(<Prim prim=Fork/>).into_any(),
            ("⊟⊃¯+", 2, "X", "Eastern Kingbird"),
        ),
        (
            view!(<Prim prim=Fork/>).into_any(),
            ("⊟⊃+¯", 2, "χ", "Western Kingbird"),
        ),
        (
            view!(<Prim prim=Bracket/>).into_any(),
            ("⊟⊓¯+", 3, "R", "Eastern Parotia"),
        ),
        (
            view!(<Prim prim=Bracket/>).into_any(),
            ("⊟⊓+¯", 3, "ρ", "Western Parotia"),
        ),
        (
            view!(<Prim prim=Fork/>).into_any(),
            ("⊟⊃+-", 2, "Φ1", "Pheasant"),
        ),
        (
            view!(<Prim prim=Bracket/>).into_any(),
            ("⊟⊓-+", 4, "Ê", "Bald Eagle"),
        ),
    ];
    let combinators = combinators
        .into_iter()
        .map(|(code, (example, inputs, symbol, bird))| {
            let mut ex = String::new();
            for (i, line) in example.lines().enumerate() {
                if i > 0 {
                    ex.push('\n');
                }
                ex.push_str(line);
                if !line.starts_with('#') {
                    for i in 0..inputs {
                        let a = i * 3 + 1;
                        ex.push_str(&format!(" {}_{}_{}", a, a + 1, a + 2));
                    }
                    ex.push_str("  ");
                }
            }
            let diagram = format!("/combinators/{symbol}.svg");
            let note = ["N", "ν", "X", "χ", "R", "ρ"].contains(&symbol).then(|| {
                view! {
                    <sup>" "<span
                        class="help-note"
                        title="N, ν, X, χ, R, and ρ are not standard named combinators. They are included here because Uiua can express them easily.">
                        "*"
                    </span></sup>
                }
            });
            let symbol_view = if let Some(sym) = symbol.strip_suffix(|c: char| c.is_ascii_digit()) {
                let sub = symbol.chars().rev().take_while(char::is_ascii_digit).collect::<String>();
                view!({ sym }<sub>{ sub }</sub>).into_any()
            } else {
                symbol.into_any()
            };
            let onclick = {
                let diagram = diagram.clone();
                move |_| {
                    window().open_with_url_and_target(&diagram, "_blank").unwrap();
                }
            };
            view! {
                <tr>
                    <td>{ symbol_view }{ note }</td>
                    <td>{ bird }</td>
                    <td>{ code }</td>
                    <td><Editor example={&ex} nonprogressive=true/></td>
                    <td><div style="position: relative">
                        <img
                            src={diagram}
                            aria-label={bird}
                            class="combinator-diagram"/>
                        <button
                            class="editor-right-button"
                            style="position: absolute; top: 0; right: 0;"
                            data-title="Open SVG"
                            on:click=onclick>
                            "🔗"
                        </button>
                    </div></td>
                </tr>
            }
        })
        .collect::<Vec<_>>();
    view! {
        <Title text=format!("Combinators - {} Docs", lang())/>
        <h1>"Combinators"</h1>
        <p>"This page contains a list of implementations of common combinators in "{lang}". While it's not really necessary to know these to write "{lang}" programs, you may find the information interesting."</p>
        <p>"A combinator is a function that only refers to its arguments. "<a href="https://en.wikipedia.org/wiki/Combinatory_logic">"Combinatory logic"</a>" is the branch of logic that deals with combinators."</p>
        <p>"Ever since Raymond Smullyan's book "<a href="https://en.wikipedia.org/wiki/To_Mock_a_Mockingbird">"To Mock a Mockingbird"</a>", people have been calling combinators by bird names. These bird names are included in the table."</p>
        <Hd id="reading">"Reading the Table"</Hd>
        <p>"Each entry in the table contains a diagram of the combinator. The letters "<code>"F"</code>", "<code>"G"</code>", and "<code>"H"</code>" represent the first, second, and third functions involved in the combinator. The letters "<code>"a"</code>", "<code>"b"</code>", "<code>"c"</code>", and "<code>"d"</code>" represent the arguments."</p>
        <p>"For the purpose of the examples, "<code>"a"</code>" is always the array "<code>"1_2_3"</code>", "<code>"b"</code>" is always the array "<code>"4_5_6"</code>", etc."</p>
        <p>"The left-most function in the example stands in for "<code>"F"</code>", the \"top-most\" function in the combinator."</p>
        <br/>
        <hr/>
        <br/>
        <table class="header-centered-table cell-centered-table" style="width: 100%">
            <tr>
                <th title="Symbol">"Sym."</th>
                <th>"Bird"</th>
                <th>"Code"</th>
                <th style="width: 100%">"Example"</th>
                <th>"Diagram"</th>
            </tr>
            { combinators }
        </table>
        <p>"This page is inspired by the "<a href="https://mlochbaum.github.io/BQN/doc/birds.html">"similar page"</a>" on the BQN website. The diagrams are also inspired by "<a href="https://mlochbaum.github.io/BQN/doc/tacit.html#combinators">"BQN's combinator diagrams"</a>"."</p>
        <p>"I referenced "<a href="https://combinatorylogic.com/table.html">"these"</a>" "<a href="https://www.angelfire.com/tx4/cus/combinator/birds.html">"lists"</a>" of combinators when making this page."</p>
    }
}

#[component]
pub fn Idioms() -> impl IntoView {
    fn idioms() -> impl IntoView {
        let src = include_str!("../text/idioms.ua");
        let mut idioms = Vec::new();
        for text in src.split("\n\n").flat_map(|s| s.split("\r\n\r\n")) {
            let mut comment = String::new();
            let mut code = String::new();
            let mut lines = text.split('\n').filter(|line| !line.is_empty());
            for (i, line) in lines.by_ref().enumerate() {
                if line.starts_with("# ") {
                    if i > 0 {
                        comment.push('\n');
                    }
                    comment.push_str(line.trim_start_matches("# "));
                } else {
                    code.push_str(line);
                    for line in lines {
                        code.push('\n');
                        code.push_str(line);
                    }
                    break;
                }
            }
            idioms.push(view!(<tr>
                <td style="white-space: pre-wrap">{comment}</td>
                <td><Editor example={&code}/></td>
            </tr>));
        }
        idioms
    }

    view! {
        <Title text=format!("Idioms - {} Docs", lang())/>
        <h1>"Idioms"</h1>
        <p>"This page contains short "{lang}" idioms that may be non-obvious from simply knowing the primitives themselves."</p>
        <p>"You can contribute to this list by submitting a PR to the repo. The list is defined "<a href="https://github.com/uiua-lang/uiua/blob/main/site/text/idioms.ua">"here"</a>". Keep in mind these are meant to be both short and useful. Idioms above 10 characters in length (without inputs), or which are not useful for everyday tasks, will not be accepted."</p>
        <table class="bordered-table" style="width: 100%; table-layout: fixed">
            <colgroup>
                <col style="width: 50%"/>
                <col style="width: max(50%, 10em)"/>
            </colgroup>
            { idioms() }
        </table>
    }
}

#[component]
pub fn Aliases() -> impl IntoView {
    use Primitive::*;
    view! {
        <Title text=format!("Aliases - {} Docs", lang())/>
        <h1>"Aliases"</h1>
        <div>
            <p>"Below are listed the various ways the Uiua formatter converts lowercase ASCII text into glyphs."</p>
            <p>"Note that these are in "<em>"addition"</em>" to prefix names for glyphs."</p>
        </div>
        <div class="wider">
            <div>
                <Hd id="aliases">"Aliases"</Hd>
                <p>"Some primitives have aliases that are not prefixes of the primitive's name, not unique, or less than 3 characters long. These aliases are listed in the table below."</p>
                <table class="bordered-table" style="width: 100%">
                    <tr><th>"Primitive"</th><th>"Aliases"</th></tr>
                    { aliases() }
                </table>
            </div>
            <div>
                <Hd id="planet-aliases">"Planet Aliases"</Hd>
                <p>"As discussed in the "<A href="/tutorial/More Argument Manipulation#planet-notation">"Planet Notation"</A>" tutorial, sequences of some primitives can be represented by sequences of corresponding characters. These compose arbitrarily long."</p>
                <p>"The rules are:"</p>
                <table class="bordered-table all-centered-table" style="width: 100%">
                    <tr><th>"Where"</th><th>"Characters"</th><th>"Formats to"</th></tr>
                    <tr><td>"Inner Sequence"</td><td><code>"d"</code>" / "<code>"g"</code></td><td><Prim prim=Dip/>" / "<Prim prim=Gap/></td></tr>
                    <tr><td>"Ending"</td><td><code>"i"</code>" / "<code>"p"</code>" / "<code>"f"</code></td><td><Prim prim=Identity/>" / "<Prim prim=Pop/>" / "<Prim prim=Fix/></td></tr>
                    <tr><td>"Beginning"</td><td><code>"f"</code></td><td><Prim prim=Fork/></td></tr>
                </table>
                <p>"Some examples:"</p>
                <Editor example="[dgdi] 1 2 3 4 # Try formatting!"/>
                <Editor example="[fggiddp] 1 2 3"/>
                <Editor example="{ddf} 1 2 3"/>
            </div>
            <div>
                <Hd id="multi-aliases">"Multi-aliases"</Hd>
                <p>"Some words serve as an alias for a sequence of primitives. Each primitive is typically represented by a single character in the word."</p>
                <Editor example="dor 10 # Try formatting!"/>
                <p>"These words are listed in the table below."</p>
                <table class="bordered-table" style="width: 100%">
                    <tr><th>"Word"</th><th>"Primitives"</th></tr>
                    { multi_aliases() }
                </table>
            </div>
        </div>
    }
}

fn aliases() -> impl IntoView {
    Primitive::non_deprecated()
        .filter(|p| !p.aliases().is_empty())
        .map(|p| {
            view!(<tr><td><Prim prim=p/></td><td>{
                (p.aliases().iter())
                    .map(|&s| view!(<code>{s}</code>" "))
                    .collect::<Vec<_>>()
            }{
                (p.aliases().iter().any(|a| a.contains("&")) || matches!(p, Primitive::Sys(_)))
                    .then(|| view!(<span style="opacity: 0.7">"Temporary"</span>))
            }</td></tr>)
        })
        .collect::<Vec<_>>()
}

fn multi_aliases() -> impl IntoView {
    Primitive::multi_aliases()
        .iter()
        .map(|(name, prims)| {
            view!(<tr>
                <td><code>{*name}</code></td>
                <td>{
                    prims
                        .iter()
                        .map(|(p, _)| match p {
                            PrimComponent::Prim(p) => view!(<Prim prim=*p/>" ").into_any(),
                            p => view!(<code>{p.name()}</code>).into_any(),
                        })
                        .collect::<Vec<_>>()
                }</td>
            </tr>)
        })
        .collect::<Vec<_>>()
}
