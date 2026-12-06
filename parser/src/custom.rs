use std::fmt;

use enum_iterator::{Sequence, all};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Sequence)]
pub enum CustomGlyph {
    Left,
    Right,
    Up,
    Down,
    Same,
    Different,
    Small,
    Big,
    Smaller,
    Bigger,
    Descend,
    Ascend,
    Quote,
    Question,
    Empty,
    Diamond,
    Triangle,
    Nabla,
    Forward,
    Backward,
    Together,
    Separate,
}

impl CustomGlyph {
    pub fn all() -> impl Iterator<Item = Self> {
        all()
    }
    pub fn glyph(self) -> char {
        self.glyph_impl().0
    }
    pub fn glyph_str(self) -> &'static str {
        self.glyph_impl().1
    }
    fn glyph_impl(self) -> (char, &'static str) {
        match self {
            CustomGlyph::Left => ('⍇', "⍇"),
            CustomGlyph::Right => ('⍈', "⍈"),
            CustomGlyph::Up => ('⍐', "⍐"),
            CustomGlyph::Down => ('⍗', "⍗"),
            CustomGlyph::Same => ('⌸', "⌸"),
            CustomGlyph::Different => ('⍯', "⍯"),
            CustomGlyph::Small => ('⌻', "⌻"),
            CustomGlyph::Big => ('⌼', "⌼"),
            CustomGlyph::Smaller => ('⍃', "⍃"),
            CustomGlyph::Bigger => ('⍄', "⍄"),
            CustomGlyph::Descend => ('⍌', "⍌"),
            CustomGlyph::Ascend => ('⍓', "⍓"),
            CustomGlyph::Quote => ('⍞', "⍞"),
            CustomGlyph::Question => ('⍰', "⍰"),
            CustomGlyph::Empty => ('⎕', "⎕"),
            CustomGlyph::Diamond => ('⌺', "⌺"),
            CustomGlyph::Triangle => ('⍍', "⍍"),
            CustomGlyph::Nabla => ('⍔', "⍔"),
            CustomGlyph::Forward => ('⍁', "⍁"),
            CustomGlyph::Backward => ('⍂', "⍂"),
            CustomGlyph::Together => ('⍠', "⍠"),
            CustomGlyph::Separate => ('⌹', "⌹"),
        }
    }
    pub fn name(self) -> &'static str {
        match self {
            CustomGlyph::Left => "left",
            CustomGlyph::Right => "right",
            CustomGlyph::Up => "up",
            CustomGlyph::Down => "down",
            CustomGlyph::Same => "same",
            CustomGlyph::Different => "different",
            CustomGlyph::Small => "small",
            CustomGlyph::Big => "big",
            CustomGlyph::Smaller => "smaller",
            CustomGlyph::Bigger => "bigger",
            CustomGlyph::Descend => "descend",
            CustomGlyph::Ascend => "ascend",
            CustomGlyph::Quote => "quote",
            CustomGlyph::Question => "question",
            CustomGlyph::Empty => "empty",
            CustomGlyph::Diamond => "diamond",
            CustomGlyph::Triangle => "triangle",
            CustomGlyph::Nabla => "nabla",
            CustomGlyph::Forward => "forward",
            CustomGlyph::Backward => "backward",
            CustomGlyph::Together => "together",
            CustomGlyph::Separate => "separate",
        }
    }
    pub fn modifier_args(self) -> Option<usize> {
        Some(match self {
            Self::Diamond | Self::Triangle | Self::Nabla | Self::Forward | Self::Backward => 1,
            Self::Together | Self::Separate => 2,
            _ => return None,
        })
    }
    pub fn from_char(c: char) -> Option<Self> {
        Self::all().find(|g| g.glyph() == c)
    }
    pub fn from_format_name(name: &str) -> Option<Self> {
        if name.len() < 3 && name != "up" {
            return None;
        }
        Self::all().find(|cg| cg.name().starts_with(name))
    }
}

impl fmt::Display for CustomGlyph {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.glyph())
    }
}
