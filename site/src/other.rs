use leptos::prelude::*;
use leptos_meta::*;
use leptos_router::components::*;
use uiua::{CONSTANTS, ConstClass, PrimComponent, Primitive, SysOp};
use uiua_editor::{Editor, backend::fetch, lang};

use crate::{
    Const, Hd, Prim, Prims, markdown::markdown_view, primitive::doc_line_fragments_to_view,
};

#[component]
pub fn Technical() -> impl IntoView {
    view! {
        <Title text=format!("Technical Details - {} Docs", lang())/>
        <h1>"Technical Details"</h1>

        <Hd id="the-interpreter">"The Interpreter"</Hd>
        <p>"The "{lang}" interpreter is written in Rust."</p>
        <p>{lang}" code is compiled into an IR tree assembly. This assembly is then usually immediately executed by the interpreter."</p>
        <p>"Built-in functions are implemented in Rust so they can be as fast as possible. User-defined functions are passed around as IR trees."</p>

        <Hd id="arrays">"Arrays"</Hd>
        <p>"Values are implemented as Rust "<code>"enum"</code>"s, where each variant contains a different array type."</p>
        <p>"While the language itself only has 4 types, the interpreter can have 1 extra: a byte array. IO streams and some operations which have boolean results return byte arrays for space efficiency."</p>
        <p>"Array elements are stored in a reference-counted contiguous-memory container I call a "<em>"CowSlice"</em>" or clone-on-write slice. When an array is modified, its data is only copied if it is shared with another array. In addition, pulling out the rows of an array only increments the reference count of the data, and the row arrays have modified shapes and data offsets."</p>
        <p>"Array shapes are stored in a special array type that only allocates when there are more than 3 items."</p>

        <Hd id="website">"The Website"</Hd>
        <p>"The "{lang}" website is written using the "<a href="https://leptos.dev/">Leptos</a>" framework and hosted on GitHub pages."</p>
        <p>"Leptos compiles to webassembly, which allows the entire "{lang}" interpreter to be compiled and used by the site's editor."</p>
        <p>"The online editor is implemented as a "<code>"contenteditable"</code>" div with lots of custom behaviors."</p>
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
pub fn Install() -> impl IntoView {
    use Primitive::*;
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
        <Title text=format!("Installation - {} Docs", lang())/>
        <Hd id="installing-uiua">"Download the "{lang}" Interpreter"</Hd>
        <table class="bordered-table">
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
        <p>"If your OS is supported, then all versions of the "{lang}" interpreter can be also be downloaded from the "<a href="https://github.com/uiua-lang/uiua/releases">"releases"</a>" page."</p>
        <p>"Simply unzip the archive and execute the binary from the terminal to run the Uiua interpreter."</p>
        <p>"It is recommended to edit your "<code>"PATH"</code>" environment variable to make the "<code>"uiua"</code>" command available everywhere."</p>
        <Hd id="installing-uiua">"Build from Source"</Hd>
        <p>"The native "{lang}" interpreter can be installed via Cargo."</p>
        <p>"This requires a "<a href="https://www.rust-lang.org/tools/install">"Rust"</a>" installation (>=1.88)."</p>
        <p>"Once you have that, run one of the following commands:"</p>
        <code class="code-block">"cargo install uiua -F full"</code>
        <code class="code-block">"cargo install uiua"</code>
        <p>"On Linux, install the required development libraries before running Cargo. For the default features on Debian or Ubuntu:"</p>
        <code class="code-block">"apt install libx11-dev libffi-dev"</code>
        <p>"Other Linux distributions need the equivalent packages from their package manager."</p>
        <p>"The "<code>"-F full"</code>" flag enables all optional features. If you need more control over which features are installed, enable only the only the ones you want by passing "<code>"--features <feature>"</code>"):"</p>
        <ul>
            <li>
                <p><code>"full"</code>" - Enables all optional features below. On Debian or Ubuntu, install the default and optional dependencies together:"</p>
                <code class="code-block">"sudo apt install libx11-dev libffi-dev libasound2-dev libudev-dev pkg-config libjpeg-dev libclang-dev"</code>
            </li>
            <li>
                <p><code>"audio"</code>" - Enables audio system functions."</p>
                <p>"Additional dependencies on Debian or Ubuntu:"</p>
                <code class="code-block">"sudo apt install libasound2-dev libudev-dev pkg-config"</code>
            </li>
            <li>
                <p><code>"webcam"</code>" - Enables webcam system functions."</p>
                <p>"Additional dependencies on Debian or Ubuntu (including libclang for generating Video4Linux bindings):"</p>
                <code class="code-block">"sudo apt install libjpeg-dev libclang-dev"</code>
            </li>
            <li>
                <p><code>"window"</code>" - Enables output in a window."</p>
            </li>
        </ul>
        <p>"If you want the most recent development version of "{lang}", you can install from the git repository."</p>
        <code class="code-block">"cargo install --git https://github.com/uiua-lang/uiua uiua"</code>

        <Hd id="fonts">"Fonts"</Hd>
        <p><a href="https://github.com/uiua-lang/uiua/blob/main/src/assets/Uiua386.ttf">{lang}"386"</a>" is the only font that is updated alongside the language itself. It is a heavily modified version of BQN386. Thanks to Gifti for doing the original redesign!"</p>
        <p>"Other fonts will work, but they may look odd in some cases, especially if they do not have every glyph."</p>

        <Hd id="editor-support">"Editor Support"</Hd>
        <p>"An official "<a href="https://marketplace.visualstudio.com/items?itemName=uiua-lang.uiua-vscode">{lang}" language extension for VSCode"</a>" is available."</p>
        <p>"For Zed, an official "<a href="https://zed.dev/extensions/uiua">{lang}" extension"</a>" is available."</p>
        <p>"For Vim/Neovim, Apeiros-46B maintains a "<a href="https://github.com/Apeiros-46B/uiua.vim">{lang}" syntax highlighting plugin"</a>"."</p>
        <p>"For Vim, 0racle maintains a "<a href="https://github.com/0racle/uiua.vim">{lang}" plugin"</a>"."</p>
        <p>"Language support in Neovim is easy with "<a href="https://github.com/neovim/nvim-lspconfig">"nvim-lspconfig"</a>"."</p>
        <p>"For Emacs, crmsnbleyd maintains a "<a href="https://github.com/crmsnbleyd/uiua-ts-mode">{lang}" mode"</a>"."</p>
        <p>"For Nano, cqn-brwpna9 manatins a "<a href="https://github.com/cqn-brwpna9/uiua-nano-config">"nanorc for uiua"</a>"."</p>
        <p>"These require "{lang}" to be installed and in your "<code>"PATH"</code>"."</p>

        <Hd id="basic-usage">"Basic Usage"</Hd>
        <p>"Running just "<code>"uiua"</code>" will display the help message if there are no "<code>".ua"</code>" files in the directory."</p>
        <p>"You can initialize a "<code>"main.ua"</code>" with "<code>"uiua init"</code>"."</p>
        <p>"Once a "<code>".ua"</code>" file exists, running "<code>"uiua"</code>" will begin watching the directory for changes. If you edit and save a "<code>".ua"</code>" file, the interpreter will automatically format and run it."</p>
        <p>"You should configure you editor so that it automatically reloads files if they change on disk. This will allow you to see the formatted file as soon as it is saved."</p>
        <p>"Use "<code>"uiua <PATH>"</code>" or "<code>"uiua run [PATH]"</code>" to format and run a file without watching it."</p>
        <p>"Use "<code>"uiua fmt [PATH]"</code>" to format a file without running it."</p>
        <p>"Use "<code>"uiua test [PATH]"</code>" to run tests."</p>
        <p>"Use "<code>"uiua module update"</code>" to update Git modules."</p>

        <Hd id="the-output-window">"The Output Window"</Hd>
        <p>"If you download the native interpreter from the "<a href="https://github.com/uiua-lang/uiua/releases">"releases page"</a>", or if you build it from source with either the "<code>"window"</code>" or "<code>"full"</code>" features, you will have the option to show the output of a program (and certain system functions) in a window."</p>
        <p>"The window shows not only basic arrays, but images, gifs, and audio as well."</p>
        <p>"The window will be shown if you run any of the following commands:"</p>
        <code class="code-block">"\
uiua -w
uiua run -w <PATH>
uiua watch -w"
        </code>
        <p>"It can also be enabled by default if you set the "<code>"UIUA_WINDOW"</code>" environment variable to "<code>"1"</code>"."</p>
        <p>"The remaining arguments after a program finishes will be shown in the window. In addition, the "<Prim prim=Sys(SysOp::Show)/>", "<Prim prim=Sys(SysOp::ImShow)/>", "<Prim prim=Sys(SysOp::GifShow)/>", and "<Prim prim=Sys(SysOp::AudioPlay)/>" functions will all show their output in the window."</p>

        <Hd id="local-site">"Running the Site Locally"</Hd>
        <p>"This website is a static, single-page application. As such, it can be build and run locally, without connecting to a server."</p>
        <p>"To do this, you will need "<a href="https://www.rust-lang.org/tools/install">"Rust"</a>" installed. You will also need the "<a href="https://github.com/uiua-lang/uiua">{lang}" repository"</a>" cloned locally."</p>
        <p>"You need to have both "<a href="https://trunk-rs.github.io/trunk/">"Trunk"</a>" and the "<code>"wasm32-unknown-unknown"</code>" target installed. To get both of these, run:"</p>
        <code class="code-block">"cargo install trunk\nrustup target add wasm32-unknown-unknown"</code>
        <p>"Then, from the root of the "{lang}" repository, run:"</p>
        <code class="code-block">"cd site\ntrunk serve"</code>
        <p>"The site will be available at "<code>"http://localhost:8080"</code>"."</p>
    }
}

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
pub fn Optimizations() -> impl IntoView {
    use Primitive::*;
    view! {
        <Title text=format!("Optimizations - {} Docs", lang())/>
        <h1>"Optimizations"</h1>
        <p>"The "{lang}" interpreter contains a number of optimizations that you can take advantage of to improve the performance of your code."</p>

        <Hd id="pervasive-functions">"Pervasive Functions"</Hd>
        <p>"All pervasive functions run on arrays in hot loops that should have performance comparable to an implementation in a language like C or Rust. This includes all mathematical and comparison functions."</p>
        <p>"The interpreter does its best to re-use allocated memory when possible instead of copying. Arrays are reference-counted, so an array's memory is only copied when it is modified "<em>"and"</em>" a duplicate exists somewhere. Duplicating an array with "<Prim prim=On/>"/"<Prim prim=By/>"/etc does not copy actual array memory. It only copies pointers and increments reference counts."</p>
        <p>"In this example, only the last line results in a copy:"</p>
        <Editor no_run=true example="+1 ⇡10\n˙× ⇡10\n×+1⇡10⇡10\n+1⊸⇡10"/>
        <p>"Using pervasive functions whenever possible, on the largest arrays possible, is the best way to get good performance out of "{lang}"."</p>

        <Hd id="iterating-modifiers">"Iterating Modifiers"</Hd>
        <p>"The modifiers "<Prim prim=Reduce/>", "<Prim prim=Scan/>", and "<Prim prim=Table/>" have special-case optimizations when used with certain functions. These optimizations eliminate all interpreter overhead while the loops are running, and are therefore very fast."</p>
        <p>"This table shows which combinations are optimized:"</p>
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
        <p>"Note that these optimizations only apply to "<Prim prim=Table/>" when one or both of the input arrays is rank 0 or 1, "<em>"or"</em>" if they have the same row shapes."</p>

        <p>"The pattern "<Prims prims=[Reduce]/><code>"F"</code><Prims prims=[Table]/><code>"G"</code>" is optimized to use much less memory and run much faster than the naive implementation. This only occurs when both functions have signature "<code>"|2.1"</code>". Rather than creating the entire table and then reducing it, each reduced row is generated as it is needed."</p>
        <p>"On top of this, particular combinations of "<code>"F"</code>" and "<code>"G"</code>" are optimized to eliminate all interpreter overhead. All combinations of the following functions are optimized:"</p>
        <table class="bordered-table cell-centered-table">
            <tr><th><Prim prim=Reduce/></th><td><Prims prims=[Add, Mul, Min, Max]/></td></tr>
            <tr><th><Prim prim=Table/></th><td><Prims prims=[Add, Sub, Mul, Div, Modulo, Atan, Eq, Ne, Lt, Le, Gt, Ge, Min, Max, Complex, Join, Couple]/></td></tr>
        </table>

        <Hd id="rows"><Prim prim=Rows/></Hd>
        <p>"When used inside "<Prim prim=Rows/>", some functions have special-case implementations that operate on the whole array at once. This avoids the interpreter overhead inherent to "<Prim prim=Rows/>"."</p>
        <p>"In addition to all pervasive functions, the following functions are optimized when used inside "<Prim prim=Rows/>":"</p>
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
        <p>"This optimization applies not just to "<Prim prim=Rows/>", but also "<Prim prim=Stencil/>", "<Prims prims=[Rows, Rows]/>", "<Prims prims=[Rows, Rows, Rows]/>", etc."</p>
        <p>"Sequences of these functions inside a "<Prim prim=Rows/>" are also optimized, including sections nested in different numbers of "<Prim prim=Rows/>". "<Prim prim=Box/>" and "<Prims prims=[Un, Box]/>" are only optimized when used alone."</p>

        <Hd id="complexity">"Complexity"</Hd>
        <p>"Some combinations of functions are special-cased in the interpreter to run in less time complexity or in fewer operations than is implied by each function individually."</p>
        <p>"This table shows how various combinations of functions are optimized:"</p>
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

        <Hd id="sortedness-flags">"Sortedness Flags"</Hd>
        <p>"The interpreter can sometimes mark arrays as being sorted up and/or down. These flags allow certain short-circuiting or optimized behavior for some algorithms."</p>
        <p>"Sortedness flags are set when:"</p>
        <ul>
            <li>"An inline array with all-constant values (i.e "<code>"1_2_3"</code>" or "<code>"[7 6 6 4]"</code>") is already sorted at compile time."</li>
            <li>"The "<Prim prim=Sort/>" function is used."</li>
            <li>"The "<Prim prim=Where/>" function is used."</li>
            <li>"A range is generated with "<Prim prim=Range/>" or "<Prim prim=Un/><Prim prim=Shape/>"."</li>
            <li>"An array is passed to "<Prims prims=[Scan, Min]/>" or "<Prims prims=[Scan, Max]/>"."</li>
            <li>"Two arrays are "<Prim prim=Couple/>"d."</li>
            <li><Prim prim=Reshape/>" is called with at least one scalar argument."</li>
        </ul>
        <p>"The default behavior of most primitives is to clear sortedness flags. However, sortedness flags are maintained in these cases:"</p>
        <ul>
            <li>"A sorted array is "<Prim prim=Neg/>"d."</li>
            <li>"A sorted array is "<Prim prim=Sign/>"ed."</li>
            <li>"A sorted array is "<Prim prim=Floor/>"ed, "<Prim prim=Ceil/>"ed, or "<Prim prim=Round/>"ed."</li>
            <li>"Two sorted arrays are "<Prim prim=Add/>"ed."</li>
            <li>"A sorted array is passed to "<Prim prim=Add/>" or "<Prim prim=Sub/>" along with a scalar."</li>
            <li>"A sorted array is "<Prim prim=Mul/>"d or "<Prim prim=Div/>"d with a scalar. The sort flags will be swapped if the scalar is negative."</li>
            <li>"A sorted array is passed to "<Prim prim=Min/>" or "<Prim prim=Max/>" along with a scalar."</li>
            <li>"A sorted array is "<Prim prim=Reverse/>"d. The sort flags will be swapped."</li>
            <li>"A sorted array is "<Prim prim=Deduplicate/>"d or "<Prim prim=Classify/>"d."</li>
            <li>"A sorted array is "<Prim prim=Un/><Prim prim=Keep/>"d."</li>
            <li>"Two sorted arrays are passed to "<Prim prim=Select/>"."</li>
            <li>"A sorted array is passed as the second argument to "<Prim prim=Keep/>", "<Prim prim=Take/>", or "<Prim prim=Drop/>" (without a "<Prim prim=Fill/>" value)."</li>
            <li>"Two sorted arrays are "<Prim prim=Join/>"ed appropriately."</li>
        </ul>
        <p>"Sortedness flags are used to improve the performance of:"</p>
        <ul>
            <li><Prim prim=Sort/></li>
            <li><Prim prim=Rise/>" and "<Prim prim=Fall/></li>
            <li><Prim prim=First/><Prim prim=Rise/>" and "<Prim prim=Last/><Prim prim=Fall/></li>
            <li><Prim prim=Deduplicate/>" and "<Prim prim=Classify/></li>
            <li><Prims prims=[Reduce, Min]/>" and "<Prims prims=[Reduce, Max]/>" on rank-1 arrays"</li>
            <li><Prims prims=[Scan, Min]/>" and "<Prims prims=[Scan, Max]/>" on rank-1 arrays"</li>
            <li><Prim prim=MemberOf/>" and "<Prim prim=IndexIn/>" when searching for a single row"</li>
            <li>"The "<a href="#complexity">"above"</a>" optimizations for checking if all rows of an array are the same"</li>
            <li>"More may be added in the future"</li>
        </ul>

        <Hd id="other-optimizations">"Other Optimizations"</Hd>
        <ul>
            <li><Prim prim=Group/>" and "<Prim prim=Partition/>" are optimized to be fast with "<Prim prim=Len/>", "<Prim prim=First/>", "<Prim prim=Last/>"."</li>
            <li>
                <Prim prim=Tuples/>" with the following functions:"
                <ul>
                    <li><Prim prim=Lt/></li>
                    <li><Prim prim=Le/></li>
                    <li><Prim prim=Gt/></li>
                    <li><Prim prim=Ge/></li>
                    <li><Prim prim=Ne/></li>
                    <li><Prim prim=Eq/></li>
                    <li><Prim prim=Match/></li>
                    <li><Prims prims=[Gap, Gap]/><code>"constant"</code></li>
                    <li><Prims prims=[Gap, Len]/></li>
                </ul>
            </li>
            <li>
                "The following splitting patterns are optimized for monadic function "<code>"F"</code>":"
                <ul>
                    <li><Prims prims=[Partition]/><code>"F"</code><Prims prims=[By, Ne]/></li>
                    <li><Prims prims=[Partition]/><code>"F"</code><Prims prims=[Not, By, Mask]/></li>
                </ul>
            </li>
        </ul>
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
pub fn Subscripts() -> impl IntoView {
    use Primitive::*;

    fn subscript<'a>(prim: Primitive, meaning: &'a str, example: &'a str) -> impl IntoView + 'a {
        view!(<tr>
            <td><Prim prim=prim/></td>
            <td>{ meaning.to_string() }</td>
            <td><Editor example=example nonprogressive=true/></td>
        </tr>)
    }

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
        <Title text=format!("Subscripts - {} Docs", lang())/>
        <h1>"Subscripts"</h1>
        <p>"By suffixing some functions or modifiers with a subscript number, their behavior can be modified."</p>
        <p>"Subscript numbers are typed with a "<code>","</code>" followed by some digits. The formatter will turn them into subscript digit characters."</p>
        <p>"The following functions and modifiers are supported. Not all are stable."</p>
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

        <Hd id="sided">"Sided Subscripts"</Hd>
        <p>"Sided subscripts augment a modifier or function in a way that can be thought of as having a \"side\"."</p>
        <p>"Sided subscripts are typed like normal subscripts with "<code>","</code>", but followed by "<code>"<"</code>" for left or "<code>">"</code>" for right. The formatter will turn them into "<code>"⌞"</code>" and "<code>"⌟"</code>" respectively."</p>
        <table class="header-centered-table cell-centered-table" style="width: 100%">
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

        <Hd id="mixed">"Mixed Subscripts"</Hd>
        <p>"Some modifiers that can take both numeric and sided subscripts can take them "<em>"both"</em>" at the same time. The numeric subscript is written first, followed by the sided subscript. Additionally, the sided subscript can be followed by "<em>"another"</em>" number to specify how many times to apply the sided behavior. This second number is called the \"side quantifier\"."</p>
        <table class="header-centered-table cell-centered-table" style="width: 100%">
            <tr>
                <th>"Primitive"</th>
                <th>"Meaning"</th>
                <th style="width: 60%">"Example"</th>
            </tr>
            { mixed }
        </table>
    }
}

#[component]
pub fn Experimental() -> impl IntoView {
    view! {
        <Title text=format!("Experimental Features - {} Docs", lang())/>
        <h1>"Experimental Features"</h1>
        <p>{lang}" has a number of features that are considered experimental. They are available in the interpreter for testing, but may be removed or changed in the future."</p>
        <p>"Using experimental features requires an "<code>"# Experimental!"</code>" comment to be placed at the top of a "{lang}" source file."</p>

        <Hd id="functions-modifiers">"Experimental Functions and Modifiers"</Hd>
        <ul>{
            Primitive::non_deprecated().filter(Primitive::is_experimental).map(|prim| {
                view! { <li><Prim prim=prim/></li> }
            }).collect::<Vec<_>>()
        }</ul>

        {markdown_view(&format!(
            "{}\n\n{}",
            include_str!("../text/experimental.md"),
            include_str!("../text/ga.md"),
        ))}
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
