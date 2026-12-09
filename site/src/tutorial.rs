use std::borrow::Cow;

use enum_iterator::{Sequence, all};
use leptos::prelude::*;
use leptos_meta::*;
use leptos_router::{components::*, hooks::*, params::*};
use uiua_editor::lang;

use crate::{markdown::Markdown, title_markdown};

pub const TUTORIAL_NAMES: &[&str] = &[
    "Introduction",
    "Basic Data Manipulation and Formatting",
    "Math and Comparison",
    "Arrays",
    "Types",
    "Bindings",
    "Modifiers and Functions",
    "More Argument Manipulation",
    "Inverses",
    "Control Flow",
    "Pattern Matching",
    "More Array Manipulation",
    "Thinking With Arrays",
    "Macros",
    "Tacit Code",
    "Modules",
    "Data Definitions",
    "Testing",
];

#[derive(Debug, Clone, PartialEq, Eq, Params)]
pub struct TutorialParams {
    page: Option<String>,
}

#[component]
pub fn Tutorial() -> impl IntoView {
    move || match use_params::<OtherTutorialParams>().get() {
        Ok(params) => view! {
            <A href="/docs">"Back to Docs Home"</A>
            <br/>
            <br/>
            { params.page.view() }
            <br/>
            <br/>
            <A href="/docs">"Back to Docs Home"</A>
        }
        .into_any(),
        Err(_) => {
            let params = use_params::<TutorialParams>().get().unwrap();
            page_view(
                (params.page.as_deref())
                    .filter(|s| !s.is_empty())
                    .unwrap_or("Introduction"),
            )
            .into_any()
        }
    }
}
fn next_page(name: &str) -> Option<&'static str> {
    (TUTORIAL_NAMES.iter().copied())
        .skip_while(|&n| n != name)
        .nth(1)
}
fn prev_page(name: &str) -> Option<&'static str> {
    (TUTORIAL_NAMES.iter().rev().copied())
        .skip_while(|&n| n != name)
        .nth(1)
}

fn page_view(name: &str) -> impl IntoView {
    view! {
        <Title text=format!("{name} - {} Docs", lang())/>
        <A href="/docs">"Back to Docs Home"</A>
        <br/>
        <br/>
        <TutorialNav name=name/>
        <Markdown src={format!("/text/tutorial/{name}.md")}/>
        <br/>
        <br/>
        <TutorialNav name=name/>
        <br/>
        <br/>
        <A href="/docs">"Back to Docs Home"</A>
    }
}

#[component]
#[allow(clippy::needless_lifetimes)]
fn TutorialNav<'a>(name: &'a str) -> impl IntoView {
    let nm = name.to_string();
    let next = move || {
        next_page(&nm)
            .map(|p| {
                view!( <div>"Next: "<A href=format!("/tutorial/{p}")>{p}</A>" 〉"</div>).into_any()
            })
            .unwrap_or_else(|| view!( <div/>).into_any())
    };
    let nm = name.to_string();
    let previous = move || {
        prev_page(&nm)
            .map(|p| {
                view!( <div>"〈 Previous: "<A href=format!("/tutorial/{p}")>{p}</A></div>)
                    .into_any()
            })
            .unwrap_or_else(|| view!( <div/>).into_any())
    };

    view! {
        <div class="tutorial-nav">
            { previous }
            { next }
        </div>
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Sequence)]
pub enum OtherTutorialPage {
    CodeTactility,
    Documentation,
    Strings,
    Ranges,
    EvenMoreArgument,
    FilesAndStreams,
    Audio,
    Images,
}

impl OtherTutorialPage {
    pub fn path(&self) -> String {
        format!("{self:?}").to_lowercase()
    }
    pub fn view(&self) -> AnyView {
        let name = match self {
            Self::CodeTactility => "code_tactility",
            Self::Documentation => "documentation",
            Self::Strings => "strings",
            Self::Ranges => "ranges",
            Self::EvenMoreArgument => "even_more_argument",
            Self::FilesAndStreams => "files_and_streams",
            Self::Audio => "audio",
            Self::Images => "images",
        };
        let title = match self {
            Self::Audio => "Audio Output",
            _ => self.title(),
        };
        title_markdown(
            title,
            &format!("/text/other_tutorial/{name}.md"),
            ().into_any(),
        )
        .into_any()
    }
    pub fn title(&self) -> &'static str {
        match self {
            OtherTutorialPage::Strings => "Strings",
            OtherTutorialPage::FilesAndStreams => "Files and Streams",
            OtherTutorialPage::EvenMoreArgument => "Even More Argument Manipulation",
            OtherTutorialPage::Audio => "Audio",
            OtherTutorialPage::Images => "Images and GIFs",
            OtherTutorialPage::Documentation => "Documenting Code",
            OtherTutorialPage::CodeTactility => "Code Tactility",
            OtherTutorialPage::Ranges => "Ranges",
        }
    }
    pub fn description(&self) -> Cow<'static, str> {
        Cow::Borrowed(match self {
            OtherTutorialPage::Strings => "how to manipulate strings",
            OtherTutorialPage::FilesAndStreams => "how to read and write files and streams",
            OtherTutorialPage::EvenMoreArgument => "more ways to manipulate arguments",
            OtherTutorialPage::Audio => "how to generate and play audio",
            OtherTutorialPage::Images => "how to generate images and GIFs",
            OtherTutorialPage::Documentation => {
                return Cow::Owned(format!("how to document {} code", lang()));
            }
            OtherTutorialPage::CodeTactility => "tools for debugging and editing code",
            OtherTutorialPage::Ranges => "various ways to generate ranges",
        })
    }
}

impl ParamToString for OtherTutorialPage {
    fn param_to_string(&self, _: &str) -> Option<String> {
        Some(self.path())
    }
}

impl IntoParam for OtherTutorialPage {
    fn into_param(value: Option<&str>, name: &str) -> Result<Self, ParamsError> {
        all::<OtherTutorialPage>()
            .find(|p| p.path() == value.unwrap_or(""))
            .ok_or_else(|| ParamsError::MissingParam(name.to_string()))
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Params)]
pub struct OtherTutorialParams {
    pub page: OtherTutorialPage,
}
