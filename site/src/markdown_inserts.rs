use std::fmt::Display;

use leptos::prelude::*;
use leptos_router::components::A;
use uiua::{EXAMPLE_UA, Primitive};
use uiua_editor::{Editor, backend::fetch};

use crate::{Prim, Prims};

pub fn inline_insert(literal: &str) -> Option<AnyView> {
    match literal {
        "EXPERIMENTAL FUNCTIONS AND MODIFIERS" => {
            return Some(
                view! {
                    <ul id="functions-modifiers">{
                        Primitive::non_deprecated().filter(Primitive::is_experimental).map(|prim| {
                            view! { <li><Prim prim=prim/></li> }
                        }).collect::<Vec<_>>()
                    }</ul>
                }
                .into_any(),
            );
        }
        "NUMERIC SUBSCRIPTS TABLE" => return Some(view!(<NumericSubscriptsTable/>).into_any()),
        "SIDED SUBSCRIPTS TABLE" => return Some(view!(<SidedSubscriptsTable/>).into_any()),
        "MIXED SUBSCRIPTS TABLE" => return Some(view!(<MixedSubscriptsTable/>).into_any()),
        "ITERATING MODIFIER OPTIMIZATIONS TABLE" => {
            return Some(view!(<IteratingModifierOptimizationsTable/>).into_any());
        }
        "REDUCE TABLE OPTIMIZATIONS TABLE" => {
            return Some(view!(<ReduceTableOptimizationsTable/>).into_any());
        }
        "ROWS OPTIMIZATIONS TABLES" => return Some(view!(<RowsOptimizationsTables/>).into_any()),
        "COMPLEXITY OPTIMIZATIONS TABLE" => {
            return Some(view!(<ComplexityOptimizationsTable/>).into_any());
        }
        "INSTALL TABLE" => return Some(view!(<InstallTable/>).into_any()),
        "EXAMPLE.UA" => return Some(view!(<Editor example=EXAMPLE_UA/>).into_any()),
        "END OF TUTORIAL LIST" => {
            return Some(
                view! {
                    <ul>
                        <li><A href="/docs#functions">"The list of all functions"</A></li>
                        <li><A href="/docs#other-tutorials">
                            "Other tutorials about more specific topics"
                        </A></li>
                        <li><A href="/docs#other-docs">"Other language topics"</A></li>
                        <li>"The online "<A href="/pad">"pad"</A>" for writing longer code"</li>
                    </ul>
                }
                .into_any(),
            );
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
            let comp_table =
                primitive_rows([Eq, Ne, Lt, Gt, Le, Ge, Min, Max, Floor, Ceil, Round], true);
            return Some(
                view!(<div id="ascii-glyphs">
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
                .into_any(),
            );
        }
        "ARG MODIFIER TABLE" => {
            return Some(
                view!(<table class="bordered-table header-centered-table">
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
                .into_any(),
            );
        }
        _ => {}
    }
    None
}

fn maybe_code<T: Display>(val: Option<T>) -> impl IntoView {
    if let Some(val) = val {
        view! {  <code>{ val.to_string() }</code> }.into_any()
    } else {
        view! {  "" }.into_any()
    }
}

async fn install_metadata(endpoint: &str) -> Result<serde_json::Value, String> {
    let text = fetch(&format!(
        "https://api.github.com/repos/uiua-lang/uiua/{endpoint}"
    ))
    .await?;
    serde_json::from_str(&text).map_err(|e| e.to_string())
}

fn install_asset(release: &serde_json::Value, target: &str) -> Option<String> {
    let suffix = format!("-{target}.zip");
    (release["assets"].as_array()?.iter()).find(|asset| {
        asset["name"]
            .as_str()
            .is_some_and(|name| name.starts_with("uiua-") && name.ends_with(&suffix))
    })?["browser_download_url"]
        .as_str()
        .map(str::to_string)
}

#[component]
fn InstallTable() -> impl IntoView {
    let navigator = window().navigator();
    let user_agent = navigator.user_agent().unwrap_or_default().to_lowercase();
    let platform = navigator.platform().unwrap_or_default().to_lowercase();
    let arm = ["arm", "aarch64"]
        .iter()
        .any(|arch| user_agent.contains(arch) || platform.contains(arch));
    let download = if ["android", "iphone", "ipad", "ipod", "cros"]
        .iter()
        .any(|os| user_agent.contains(os))
        || (platform.contains("mac") && navigator.max_touch_points() > 1)
    {
        None
    } else if platform.contains("win") {
        Some((
            "Windows",
            if arm {
                "aarch64-pc-windows-msvc"
            } else {
                "x86_64-pc-windows-msvc"
            },
        ))
    } else if platform.contains("mac") {
        Some((
            "macOS",
            if arm {
                "aarch64-apple-darwin"
            } else {
                "x86_64-apple-darwin"
            },
        ))
    } else if platform.contains("linux")
        && ["aarch64", "arm64"]
            .iter()
            .any(|arch| user_agent.contains(arch) || platform.contains(arch))
    {
        Some(("Linux", "aarch64-unknown-linux-gnu"))
    } else if platform.contains("linux")
        && ["x86_64", "amd64"]
            .iter()
            .any(|arch| user_agent.contains(arch) || platform.contains(arch))
    {
        Some(("Linux", "x86_64-unknown-linux-gnu"))
    } else {
        None
    };
    let build_commit = LocalResource::new(|| async {
        let commit = install_metadata("commits/latest").await?;
        commit["sha"]
            .as_str()
            .map(str::to_string)
            .ok_or_else(|| "Missing build commit".to_string())
    });
    let build_release = LocalResource::new(|| install_metadata("releases/tags/latest"));
    let full_release = LocalResource::new(|| install_metadata("releases/latest"));
    let prerelease = LocalResource::new(|| async {
        for page in 1.. {
            let releases = install_metadata(&format!("releases?per_page=100&page={page}")).await?;
            let releases = releases.as_array().ok_or("Missing release list")?;
            if releases.is_empty() {
                return Ok::<_, String>(None);
            }
            if let Some(release) = releases.iter().find(|release| {
                release["prerelease"] == true
                    && release["draft"] == false
                    && release["tag_name"] != "latest"
            }) {
                return Ok(Some(release.clone()));
            }
        }
        unreachable!()
    });
    let metadata_link = |metadata: Option<Result<String, String>>, commit: bool| match metadata {
        Some(Ok(value)) => {
            let (href, text) = if commit {
                (
                    format!("https://github.com/uiua-lang/uiua/commit/{value}"),
                    value.chars().take(7).collect::<String>(),
                )
            } else {
                (
                    format!(
                        "https://github.com/uiua-lang/uiua/releases/tag/{}",
                        urlencoding::encode(&value)
                    ),
                    value,
                )
            };
            view! { <a href=href><code>{text}</code></a> }.into_any()
        }
        Some(Err(_)) => view! { "unavailable" }.into_any(),
        None => view! { "Loading..." }.into_any(),
    };
    let download_link = move |label,
                              version: AnyView,
                              published: Option<String>,
                              href: String,
                              direct: bool| {
        let text = match download {
            Some((os, _)) if direct => format!("Download for {os}"),
            _ => "View downloads".into(),
        };
        view! {
            <tr>
                <th scope="row">{label}</th>
                <td>{version}</td>
                <td>{published.map(|timestamp| {
                    let date = timestamp.split('T').next().unwrap_or(&timestamp).to_string();
                    view! { <time datetime=timestamp.clone() title=timestamp>{date}</time> }.into_any()
                }).unwrap_or_else(|| view! { "—" }.into_any())}</td>
                <td><a href=href>{text}</a></td>
            </tr>
        }
    };
    let release_download =
        move |label, version, release: Option<serde_json::Value>, fallback: &str| {
            let asset = release.as_ref().and_then(|release| {
                download.and_then(|(_, target)| install_asset(release, target))
            });
            let direct = asset.is_some();
            let href = asset
                .or_else(|| release.as_ref()?["html_url"].as_str().map(str::to_string))
                .unwrap_or_else(|| fallback.to_string());
            let published = release
                .as_ref()
                .and_then(|release| release["published_at"].as_str())
                .map(str::to_string);
            download_link(label, version, published, href, direct)
        };
    view! {
        <table id="installing-uiua" class="bordered-table">
            <thead><tr>
                <th scope="col">"Release"</th>
                <th scope="col">"Version / commit"</th>
                <th scope="col">"Published (UTC)"</th>
                <th scope="col">"Download"</th>
            </tr></thead>
            <tbody>
            {move || release_download(
                view!("Latest "<code>"main"</code>).into_any(),
                metadata_link(build_commit.get(), true),
                build_release.get().and_then(Result::ok),
                "https://github.com/uiua-lang/uiua/releases/tag/latest",
            )}
            {move || match prerelease.get() {
                Some(Ok(Some(release))) => {
                    let version = release["tag_name"].as_str().unwrap_or("unavailable").to_string();
                    release_download(
                        view!("Latest pre-release").into_any(),
                        metadata_link(Some(Ok(version)), false),
                        Some(release),
                        "https://github.com/uiua-lang/uiua/releases"
                    ).into_any()
                }
                Some(Ok(None)) => view! {
                    <tr>
                        <th scope="row">"Latest pre-release"</th>
                        <td colspan="3">"No pre-release available"</td>
                    </tr>
                }.into_any(),
                Some(Err(_)) => view! {
                    <tr>
                        <th scope="row">"Latest pre-release"</th>
                        <td colspan="2">"Could not load downloads"</td>
                        <td><a href="https://github.com/uiua-lang/uiua/releases">"View releases"</a></td>
                    </tr>
                }.into_any(),
                None => view! {
                    <tr>
                        <th scope="row">"Latest pre-release"</th>
                        <td colspan="3">"Loading..."</td>
                    </tr>
                }.into_any(),
            }}
            {move || {
                let release = full_release.get();
                let version = metadata_link(release.as_ref().map(|result| {
                    result.as_ref()
                        .map(|release| release["tag_name"].as_str().unwrap_or("unavailable").to_string())
                        .map_err(Clone::clone)
                }), false);
                release_download(
                    view!("Latest full release").into_any(),
                    version, release.and_then(Result::ok),
                    "https://github.com/uiua-lang/uiua/releases/latest"
                )
            }}
            </tbody>
        </table>
    }
}

#[component]
fn IteratingModifierOptimizationsTable() -> impl IntoView {
    use Primitive::*;
    view! {
        <table class="bordered-table cell-centered-table">
            <tr>
                <th/>
                <th><Prims prims=[Add, Sub, Mul, Div, Modulo, Atan, Min, Max]/></th>
                <th><Prims prims=[Eq, Ne]/></th>
                <th><Prims prims=[Lt, Le, Gt, Ge]/></th>
                <th><Prim prim=Join glyph_only=true/></th>
                <th><Prims prims=[Couple, Complex]/></th>
            </tr>
            <tr><th><Prim prim=Table/></th> <td>"✔"</td> <td>"✔"</td> <td>"✔"</td> <td>"✔"</td> <td>"✔"</td></tr>
            <tr><th><Prim prim=Reduce/></th> <td>"✔"</td> <td></td>  <td></td> <td>"✔"</td> <td></td></tr>
            <tr><th><Prim prim=Scan/></th> <td>"✔"</td>  <td>"✔"</td> <td>"✔"</td> <td></td> <td></td></tr>
        </table>
    }
}

#[component]
fn ReduceTableOptimizationsTable() -> impl IntoView {
    use Primitive::*;
    view! {
        <table class="bordered-table cell-centered-table">
            <tr><th><Prim prim=Reduce/></th><td><Prims prims=[Add, Mul, Min, Max]/></td></tr>
            <tr><th><Prim prim=Table/></th><td><Prims prims=[Add, Sub, Mul, Div, Modulo, Atan, Eq, Ne, Lt, Le, Gt, Ge, Min, Max, Complex, Join, Couple]/></td></tr>
        </table>
    }
}

#[component]
fn RowsOptimizationsTables() -> impl IntoView {
    use Primitive::*;
    view! {
        <div style="display: flex; gap: 1em">
            <table class="bordered-table cell-centered-table">
                <tr><td><Prim prim=Deshape/></td></tr>
                <tr><td><Prim prim=Reverse/></td></tr>
                <tr><td><Prim prim=Transpose/></td></tr>
                <tr><td><Prim prim=Classify/></td></tr>
                <tr><td><Prim prim=Fix/></td></tr>
                <tr><td><Prims prims=[Un, Fix] show_names=true/></td></tr>
                <tr><td><Prim prim=Box/></td></tr>
                <tr><td><Prims prims=[Un, Box] show_names=true/></td></tr>
                <tr><td><Prim prim=First/></td></tr>
                <tr><td><Prim prim=Last/></td></tr>
                <tr><td><Prim prim=Rise/></td></tr>
                <tr><td><Prim prim=Fall/></td></tr>
                <tr><td><Prims prims=[Sort]/>" / "<Prims prims=[Select, By, Rise]/></td></tr>
                <tr><td><Prims prims=[Reverse, Sort]/>" / "<Prims prims=[Select, By, Fall]/></td></tr>
            </table>
            <table class="bordered-table cell-centered-table">
                <tr><td><Prims prims=[Gap, Rand] show_names=true/></td></tr>
                <tr><td><Prims prims=[On, Rand] show_names=true/></td></tr>
                <tr><td><Prims prims=[By, Rand] show_names=true/></td></tr>
                <tr><td><Prim prim=Gap/><code>"constant"</code></td></tr>
                <tr><td><Prim prim=On/><code>"constant"</code></td></tr>
                <tr><td><Prim prim=By/><code>"constant"</code></td></tr>
                <tr><td><Prims prims=[Content, Len] show_names=true/></td></tr>
                <tr><td><Prims prims=[Un, Couple] show_names=true/></td></tr>
                <tr><td><Prims prims=[Un, Join] show_names=true/></td></tr>
                <tr><td><Prim prim=Match/></td></tr>
                <tr><td><Prim prim=Rotate/></td></tr>
                <tr><td><Prim prim=Reduce/></td></tr>
            </table>
        </div>
    }
}

#[component]
fn ComplexityOptimizationsTable() -> impl IntoView {
    use Primitive::*;
    view! {
        <table class="bordered-table cell-centered-table">
            <tr><th>"Functions"</th><th style="text-align: center">"Naive Implementation"</th><th>"Optimized Implementation"</th></tr>
            <tr><th><Prims prims=[First, Rise]/></th><td>"O(nlogn)"</td><td>"O(n)"</td></tr>
            <tr><th><Prims prims=[Last, Rise]/></th><td>"O(nlogn)"</td><td>"O(n)"</td></tr>
            <tr><th><Prims prims=[First, Fall]/></th><td>"O(nlogn)"</td><td>"O(n)"</td></tr>
            <tr><th><Prims prims=[Last, Fall]/></th><td>"O(nlogn)"</td><td>"O(n)"</td></tr>
            <tr><th><Prims prims=[First, Sort]/></th><td>"O(nlogn)"</td><td>"O(n)"</td></tr>
            <tr><th><Prims prims=[Last, Sort]/></th><td>"O(nlogn)"</td><td>"O(n)"</td></tr>
            <tr><th><Prims prims=[Match, By, Sort]/></th><td>"O(nlogn)"</td><td>"O(n)"</td></tr>
            <tr><th><Prims prims=[First, Where]/></th><td>"O(n)"</td><td>"Stop at first non-zero from front"</td></tr>
            <tr><th><Prims prims=[Last, Where]/></th><td>"O(n)"</td><td>"Stop at first non-zero from back"</td></tr>
            <tr><th><Prims prims=[Select, By, Rise]/></th><td>"Create intermediate "<Prim prim=Rise/>" array"</td><td>"Just sort"</td></tr>
            <tr><th><Prims prims=[Select, By, Fall]/></th><td>"Create intermediate "<Prim prim=Fall/>" array"</td><td>"Just sort"</td></tr>
            <tr><th><Prims prims=[Reverse, Sort]/></th><td>"Sort then reverse"</td><td>"Sort backwards"</td></tr>
            <tr><th><Prims prims=[Dip, Dip, Dip]/>"…"</th><td><Prim prim=Dip/>" n times"</td><td>"Single "<Prim prim=Dip/>" of n values"</td></tr>
            <tr><th><Prims prims=[Transpose, Transpose, Transpose]/>"…"</th><td><Prim prim=Transpose/>" n times"</td><td>"Single "<Prim prim=Transpose/></td></tr>
            <tr><th><Prims prims=[Len, Where]/></th><td>"Make "<Prim prim=Where/>" then get "<Prim prim=Len/></td><td>"Just count"</td></tr>
            <tr><th><Prims prims=[MemberOf, Range]/></th><td>"Make "<Prim prim=Range/>" then check "<Prim prim=MemberOf/></td><td>"Just check bounds"</td></tr>
            <tr><th><Prims prims=[MemberOf, Deshape]/><code>"₂"</code><Prims prims=[Range]/></th><td>"Make "<Prim prim=Range/>" then "<Prim prim=Deshape/>" then check "<Prim prim=MemberOf/></td><td>"Just check bounds"</td></tr>
            <tr><th><Prim prim=First glyph_only=true/>"/"<Prim prim=Last glyph_only=true/> <Prims prims=[Un, Sort]/></th><td><Prims prims=[Un, Sort] show_names=true/>" then take the "<Prim prim=First/>"/"<Prim prim=Last/></td><td>"Just pick a random row"</td></tr>
            <tr><th><Prims prims=[Match, By, Rotate]/><code>"1"</code></th><td>"Make a copy, "<Prim prim=Rotate/>", and "<Prim prim=Match/></td><td>"Just check that every row is the same"</td></tr>
            <tr><th><Prims prims=[Reduce, Mul, Stencil, Match]/></th><td><Prim prim=Stencil/>" then "<Prim prim=Reduce/></td><td>"Just check that every row is the same"</td></tr>
            <tr><th><Prims prims=[Abs, Complex]/></th><td>"Make intermediate "<Prim prim=Complex/>" array then get "<Prim prim=Abs/></td><td>"Directly compute the magnitude"</td></tr>
            <tr><th><Prims prims=[Slf, Mul, Abs]/></th><td>"Do a "<Prim prim=Sqrt/>" and then "<Prims prims=[Slf, Mul]/>" on complexes"</td><td>"Directly compute the squared magnitude"</td></tr>
            <tr><th><Prims prims=[Eq,Last,By,Un,Reduce,Mul]/></th><td>"Create the entire factor array and then get the last row"</td><td>"Directly check if the number is composite"</td></tr>
        </table>
    }
}

fn subscript<'a>(prim: Primitive, meaning: &'a str, example: &'a str) -> impl IntoView + 'a {
    view!(<tr>
        <td><Prim prim=prim/></td>
        <td>{ meaning.to_string() }</td>
        <td><Editor example=example nonprogressive=true/></td>
    </tr>)
}

#[component]
fn NumericSubscriptsTable() -> impl IntoView {
    use Primitive::*;
    let numeric = vec![
        subscript(Couple, "Group N arrays as rows", "{⊟₃ 1 2 3 4 5}"),
        subscript(Join, "Join N arrays", "⊂₃ 1 2_3 4"),
        subscript(Box, "Group N arrays as boxed rows", "□₃ 1_2_3 5 \"wow\""),
        subscript(Deshape, "Change rank", "♭₂ ⇡ 2_2"),
        subscript(
            Transpose,
            "Only first N axes",
            "# Experimental!\n△ ⍉₃ °△1_2_3_4_5",
        ),
        subscript(Sqrt, "Nth root", "√₃ [8 27 125]"),
        subscript(Neg, "Turn one Nth in the complex plane", "⍥₄⊸¯₄ 1"),
        subscript(Exp, "Base N exponential", "ₑ₂ 8"),
        subscript(Round, "To N decimal places", "⁅₃ π"),
        subscript(Floor, "To N decimal places", "# Experimental!\n⌊₄ π\n⌊₄ τ"),
        subscript(Ceil, "To N decimal places", "# Experimental!\n⌈₄ π\n⌈₄ τ"),
        subscript(First, "First N values", "⊢₂ \"hello\""),
        subscript(Last, "Last N values", "⊣₂ \"hello\""),
        subscript(Bits, "Force N bits", "⋯₄ [1 2 3]"),
        subscript(Parse, "Parse in base N", "⋕₁₆ \"beef\""),
        subscript(Keep, "Keep along N axes", "▽₂ 1.5 [1_2_3_4 5_6_7_8]"),
        subscript(Rand, "Random integer", "⚂₁₀₀"),
        subscript(Len, "Length of the Nth axis", "⧻₁ °△2_3_4_5"),
        subscript(Shape, "Shape of the first N axes", "△₂ °△2_3_4_5"),
        subscript(Range, "Start offset", "⇡₁ 5"),
        subscript(
            Occurrences,
            "Within first N occurrences",
            "⧆₁ \"lego helmet\"",
        ),
        subscript(Classify, "Rank-N subrows", "⊛₀ [\"hello\"\"world\"]"),
        subscript(Rise, "Rank-N sort indices", "⍏₀ [\"cd\"\"ad\"]"),
        subscript(Fall, "Rank-N sort indices", "⍖₀ [\"cd\"\"ad\"]"),
        subscript(On, "First N values", "{⟜₂[⊙⊙∘] 1 2 3}"),
        subscript(By, "Last N values", "{⊸₂[⊙⊙∘] 1 2 3}"),
        subscript(With, "Last N values", "{⤙₂[⊙⊙∘] 1 2 3}"),
        subscript(Off, "First N values", "{⤚₂[⊙⊙∘] 1 2 3}"),
        subscript(Both, "Apply to N argument sets", "[∩₃+ 1 2 3 4 5 6]"),
        subscript(
            Reach,
            "# Experimental!\nInclude first N values",
            "∪₂⊟₃ 1 2 3 4",
        ),
        subscript(Rows, "Apply to rank-N subarrays", "≡₁□ °△2_3_4"),
        subscript(Inventory, "Apply to rank-N subarrays", "⍚₁⇡ °△2_3"),
        subscript(
            Table,
            "Apply to rank-N subarrays",
            "⊞₀⊂[\"ab\"\"cd\"][\"123\"\"456\"]",
        ),
        subscript(Repeat, "Repetition count", "⍥₅(⊂⟜/+) [1 2]"),
        subscript(Tuples, "Tuple size", "⧅₂< ⇡4"),
        subscript(Stencil, "Window size", "◫₃∘ ⇡6"),
        subscript(Args, "Print top N values", "?₂ 1 2 3 4"),
    ];
    view! {
        <table class="header-centered-table cell-centered-table" style="width: 100%">
            <tr>
                <th>"Primitive"</th>
                <th>"Meaning"</th>
                <th style="width: 100%">"Example"</th>
            </tr>
            <tr>
                <td>"Any "<span class="dyadic-function">"dyadic"</span>" pervasive function"</td>
                <td>"Constant first argument"</td>
                <td><Editor example="⊃+₁×₂ [1 2 3]" nonprogressive=true/></td>
            </tr>
            <tr>
                <td><Prims prims=[Select, Pick, Take, Drop, Rotate, Orient, Base]/></td>
                <td>"Constant first argument"</td>
                <td><Editor example="⊃↙₂↻₃ [1 2 3 4 5]" nonprogressive=true/></td>
            </tr>
            { numeric }
        </table>
    }
}

#[component]
fn SidedSubscriptsTable() -> impl IntoView {
    use Primitive::*;
    let sided = vec![
        subscript(
            Join,
            "Use the left or right argument as the item joined to the list",
            "⊂⌟ 1 2_3 ⊂⌟ 1_2 3 ⊂⌟ 1_2 3_4\n⊂⌞ 1 2_3 ⊂⌞ 1_2 3 ⊂⌞ 1_2 3_4",
        ),
        subscript(
            Both,
            "Use left-most or right-most argument twice",
            "[∩⌞⊟ @a@b@c]\n[∩⌟⊟ @a@b@c]",
        ),
        subscript(
            Bracket,
            "Use left-most or right-most argument twice",
            "{⊓⌞⊟□₂ @a@b@c}\n{⊓⌟⊟□₂ @a@b@c}",
        ),
        subscript(
            Rows,
            "Fix left-most or right-most argument",
            "≡⌞⊂ 1_2_3 4_5_6\n≡⌟⊂ 1_2_3 4_5_6",
        ),
        subscript(
            Inventory,
            "Fix left-most or right-most argument",
            "⍚⌞⊂ 1_2_3 4_5_6\n⍚⌟⊂ 1_2_3 4_5_6",
        ),
        subscript(
            Fill,
            "Fill on the left or right",
            "# Experimental!\n⬚⌞0[1 2_3 4_5_6]\n⬚⌟@ °⋕[1 23 456]",
        ),
        subscript(
            Slf,
            "Duplicate only the first or last argument",
            "# Experimental!\n˙⌞⊟₃ 1 2\n˙⌟⊟₃ 1 2",
        ),
        subscript(
            Backward,
            "Flip the first or last pair of arguments",
            "# Experimental!\n˜⌞⊟₃ 1 2 3\n˜⌟⊟₃ 1 2 3",
        ),
        subscript(
            Reach,
            "Call an additional function on the skipped arguments",
            "# Experimental!\n{∪⌞¯⊟ 1 2 3}\n{∪⌟⊟¯ 1 2 3}",
        ),
        subscript(
            Under,
            "Apply the undoing function to later arguments",
            "# Experimental!\n⍜⌟¯°+ ¯1.25",
        ),
        subscript(
            Fill,
            "Fill from the left instead of the right",
            "# Experimental!\n ⬚0[1_2_3 4_5 6]\n⬚⌟0[1_2_3 4_5 6]\n⬚⌞0[1_2_3 4_5 6]",
        ),
        subscript(
            Stencil,
            "Chunks aligned to the left or right",
            "◫⌞□ 2 ⇡5\n◫⌟□ 2 ⇡5",
        ),
        subscript(Tuples, "Prefixes or suffixes", "⧅⌞□ \"abcd\"\n⧅⌟□ \"abcd\""),
        subscript(Switch, "Switch on args", "⨬₂ 0_1_0 \"abc\" \"def\""),
        subscript(
            EncodeBytes,
            "Choose little or big endian",
            "# Experimental!\nbytes⌞ \"u64\" 1234567890 # Little endian\nbytes⌟ \"u64\" 1234567890 # Big endian",
        ),
    ];
    view! {
        <table id="sided" class="header-centered-table cell-centered-table" style="width: 100%">
            <tr>
                <th>"Primitive"</th>
                <th>"Meaning"</th>
                <th style="width: 60%">"Example"</th>
            </tr>
            <tr>
                <td>"Any "<span class="dyadic-function">"dyadic"</span>" pervasive function"</td>
                <td>"Fix left-most or right-most argument"</td>
                <td><Editor example="# Experimental!\n+⌞ ⊸×100 1_2_3\n+⌟ ⊸×100 1_2_3" nonprogressive=true/></td>
            </tr>
            { sided }
        </table>
    }
}

#[component]
fn MixedSubscriptsTable() -> impl IntoView {
    use Primitive::*;
    let mixed = vec![
        subscript(
            Both,
            "Apply to N sets of arguments but some arguments N times",
            "{∩₃⌞₂⊟₃} 1 2 3 4 5\n{∩₃⌟₂⊟₃} 1 2 3 4 5",
        ),
        subscript(
            Reach,
            "Call an additional function on N skipped arguments",
            "# Experimental!\n{∪₂⌟⊟₃⊟ 1 2 3 4 5}\n{∪₂⌞⊟⊟₃ 1 2 3 4 5}",
        ),
        subscript(
            Rows,
            "Apply to rank-N subarrays and fix left-most or right-most argument(s)",
            "≡₁⌞₂(⊂⊂) 1_2 3_4 [5_6 7_8]\n≡₁⌟₂(⊂⊂) [1_2 3_4] 5_6 7_8",
        ),
        subscript(
            Inventory,
            "Apply to subarrays N deep and fix left-most or right-most argument(s)",
            "⍚₁⌞₂(⊂⊂) 1_2 3_4 [5_6 7_8]\n⍚₁⌟₂(⊂⊂) [1_2 3_4] 5_6 7_8",
        ),
    ];
    view! {
        <table id="mixed" class="header-centered-table cell-centered-table" style="width: 100%">
            <tr>
                <th>"Primitive"</th>
                <th>"Meaning"</th>
                <th style="width: 60%">"Example"</th>
            </tr>
            { mixed }
        </table>
    }
}
