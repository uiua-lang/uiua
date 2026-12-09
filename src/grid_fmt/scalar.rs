//! GridFmt trait implementations for scalar types, *i.e.*, pretty-printing individual values.

use super::{ElemAlign, Grid, GridFmt, GridFmtParams};
use crate::{
    Complex, WILDCARD_CHAR, WILDCARD_NAN,
    algorithm::map::{EMPTY_CHAR, EMPTY_NAN, TOMBSTONE_CHAR, TOMBSTONE_NAN},
};
use std::f64::consts::{E, PI, SQRT_2, TAU};
use std::fmt::Write;

impl GridFmt for u8 {
    const ALIGNMENT: ElemAlign = ElemAlign::Right;

    fn grid_string(&self, _label: bool) -> String {
        self.to_string()
    }

    fn fmt_grid(&self, _params: GridFmtParams) -> Grid {
        let digit = |d: u8| char::from(b'0' + d);
        match *self {
            n @ 0..=9 => Grid::from_scalar(digit(n)),
            n @ 10..=99 => Grid::from_row([n / 10, n % 10].map(digit).into()),
            n @ 100..=255 => Grid::from_row([n / 100, n % 100 / 10, n % 10].map(digit).into()),
        }
    }
}

impl GridFmt for f64 {
    const ALIGNMENT: ElemAlign = ElemAlign::DelimOrRight(&['.']);

    fn grid_string(&self, _label: bool) -> String {
        let positive = self.abs();
        let minus = if self.is_sign_negative() { "¯" } else { "" };
        if let Ok(math_const) = MathConstant::try_from(*self) {
            math_const.to_string()
        } else if positive.is_nan() {
            format!("{minus}nan")
        } else if positive.fract() == 0.0 {
            format!("{minus}{positive}")
        } else {
            let mut pos_formatted = positive.to_string();
            if pos_formatted.len() >= 17 {
                abbreviate_consecutive_fract_digits(&mut pos_formatted);
            }
            pos_formatted.insert_str(0, minus);
            pos_formatted
        }
    }

    fn fmt_grid(&self, _params: GridFmtParams) -> Grid {
        Grid::from_utf8(&self.grid_string(false))
    }
}

struct MathConstant {
    glyph: char,
    negative: bool,
    approximate: bool,
    square_root: bool,
    numerator: u8,
    denominator: u8,
}

impl std::fmt::Display for MathConstant {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for (flag, ch) in [
            (self.approximate, '~'),
            (self.negative, '¯'),
            (self.square_root, '√'),
        ] {
            if flag {
                f.write_char(ch)?;
            }
        }
        if self.numerator >= 2 {
            assert!(!self.square_root);
            write!(f, "{}", self.numerator)?;
        }
        f.write_char(self.glyph)?;
        if self.denominator >= 2 {
            assert!(!self.square_root);
            write!(f, "/{}", self.denominator)?;
        }
        Ok(())
    }
}

impl TryFrom<f64> for MathConstant {
    type Error = ();
    fn try_from(f: f64) -> Result<Self, Self::Error> {
        if f.is_finite() && f.fract() == 0.0 {
            // None of the values being checked for are integers.
            return Err(());
        }

        let mut math = Self {
            glyph: '\0',
            negative: false,
            approximate: false,
            square_root: false,
            numerator: 1,
            denominator: 1,
        };

        let bit_eq = |n: f64| f.to_bits() == n.to_bits();

        // Special NaN values
        if f.is_nan() {
            math.glyph = if bit_eq(EMPTY_NAN) {
                '∅'
            } else if bit_eq(TOMBSTONE_NAN) {
                '⊥'
            } else if bit_eq(WILDCARD_NAN) {
                'W'
            } else {
                // Regular NaN can't be handled as a MathConstant,
                // because it gets formatted as multiple characters.
                return Err(());
            };
            return Ok(math);
        }

        let positive = f.abs();
        math.negative = f.is_sign_negative();
        let eps_eq = |n: f64| (positive - n).abs() <= f64::EPSILON;

        // Basic constants
        math.glyph = if eps_eq(PI) {
            'π'
        } else if eps_eq(TAU) {
            'τ'
        } else if eps_eq(PI / 2.0) {
            'η'
        } else if eps_eq(E) {
            'e'
        } else if positive.is_infinite() {
            '∞'
        } else {
            '\0'
        };
        if math.glyph != '\0' {
            return Ok(math);
        }

        // Simple rational multiples of tau
        for denom in [1u8, 2, 3, 4, 5, 6, 8, 9, 12] {
            let num = (positive * denom as f64) / TAU;
            let rounded = num.round();
            if rounded == 0.0 || rounded > 100.0 || (num - rounded).abs() > 8.0 * f64::EPSILON {
                continue;
            }

            math.numerator = rounded as u8;
            math.approximate = rounded != num;
            // Should multiples of 4/2 also use η/π?
            if denom == 4 {
                math.glyph = 'η';
            } else if denom == 2 {
                math.glyph = 'π';
            } else {
                math.glyph = 'τ';
                math.denominator = denom;
            }

            return Ok(math);
        }

        // Common square roots
        let sqrt_3 = 3.0_f64.sqrt();
        let sqrt_5 = 5.0_f64.sqrt();
        for (sqrt, sqr) in [
            (SQRT_2, '2'),
            (SQRT_2 / 2.0, '½'),
            (sqrt_3, '3'),
            (sqrt_3 / 2.0, '¾'),
            (sqrt_3 / 3.0, '⅓'),
            (sqrt_5, '5'),
            (sqrt_5 / 5.0, '⅕'),
        ] {
            if eps_eq(sqrt) {
                math.glyph = sqr;
                math.square_root = true;
                return Ok(math);
            }
        }

        Err(())
    }
}

fn abbreviate_consecutive_fract_digits(s: &mut String) {
    let Some(decimal_pos) = s.find('.').map(|i| i + 1) else {
        return;
    };

    debug_assert!(s.is_ascii());

    let mut consecutive_start = 0;
    let mut consecutive_len = 0;
    for (i, c) in s[decimal_pos..].char_indices() {
        let j = decimal_pos + i;
        let local_len = s[j..].chars().take_while(|&d| d == c).count();
        if local_len > consecutive_len {
            consecutive_start = j;
            consecutive_len = local_len;
        }
    }

    if consecutive_len >= 6 {
        let start = consecutive_start;
        let end = start + consecutive_len;
        let range = if end == s.len() {
            // Remove digits from the end, keeping 3 before
            (start + 3)..end
        } else {
            // Remove digits from the middle, keeping 2 before and 1 after
            (start + 2)..(end - 1)
        };
        s.replace_range(range, "…");
    }
}

impl GridFmt for Complex {
    const EMPTY_LIST_INNER: &'static str = "ℂ";

    fn fmt_grid(&self, params: GridFmtParams) -> Grid {
        if self.im.abs() == 0.0 {
            self.re.fmt_grid(params)
        } else if self.re.abs() == 0.0 {
            if self.im == 1.0 {
                Grid::from_scalar('i')
            } else if self.im == -1.0 {
                Grid::from_utf8("¯i")
            } else {
                let mut grid = self.im.fmt_grid(params);
                grid.0[0].push('i');
                grid
            }
        } else {
            let mut re = self.re.fmt_grid(params);
            let im = if self.im.abs() == 1.0 {
                String::new()
            } else {
                self.im.abs().grid_string(params.label)
            };
            let sign = if self.im < 0.0 { '-' } else { '+' };
            re.0[0].push(sign);
            re.0[0].extend(im.chars());
            re.0[0].push('i');
            re
        }
    }
}

#[cfg(feature = "ga")]
impl GridFmt for crate::Multivector {
    const LIST_SAME_LINE: bool = false;
    /// Multivectors start at 2 horizontal spaces between array elements
    /// because an individual pretty-printed multivector
    /// will (usually) already contain single spaces.
    const SEPARATION: usize = 2;
    const SUMMARY_MIN_ELEMS: usize = 100;

    fn fmt_grid(&self, _: GridFmtParams) -> Grid {
        let dims = self.dims();
        let dim_offset = (self.flavor.metric(0) != 0) as usize;
        let (mask_table, _) = crate::ga::mask_tables(dims);
        let mut s = Vec::new();
        for (i, n) in self.iter().enumerate() {
            if n == 0.0 {
                continue;
            }
            if s.is_empty() {
                if n < 0.0 {
                    s.push('¯');
                }
            } else {
                s.extend(if n > 0.0 { " + " } else { " - " }.chars());
            }
            let mask = mask_table[i];
            if n.abs() != 1.0 || mask == 0 {
                let n_grid = n.abs().fmt_grid(Default::default());
                s.extend(n_grid.0.into_iter().next().unwrap());
            }
            if mask == 0 {
                continue;
            }
            s.push('e');
            for j in 0..dims {
                if mask & (1 << j) != 0 {
                    s.push(crate::SUBSCRIPT_DIGITS[j as usize + dim_offset]);
                }
            }
            if dims == 3 && mask == 0b101 {
                let (a, b) = (s.len() - 1, s.len() - 2);
                s.swap(a, b);
            }
        }
        if s.is_empty() {
            s = vec!['0'];
        }
        Grid::from_utf32(s)
    }
}

impl GridFmt for char {
    const FORMAT_DELIMS: (&'static str, &'static str) = ("", "");
    /// Text arrays start at 0 separation because their "compressed" format means
    /// that columns only need separation starting with rank 3.
    const SEPARATION: usize = 0;
    const GRID_FMT_DELIMS: (char, char) = ('"', '"');
    const COMPRESS_LIST_GRID: bool = true;

    fn grid_string(&self, _label: bool) -> String {
        let mut buf = String::from('@');
        buf += CharFmt::new(*self, true, true);
        buf
    }

    fn fmt_grid(&self, _params: GridFmtParams) -> Grid {
        let mut row = vec!['@'];
        row += CharFmt::new(*self, true, true);
        Grid::from_utf32(row)
    }

    fn fmt_elems(elems: &[Self], shape: &[usize], params: GridFmtParams) -> Vec<Grid> {
        let Some(&str_len) = shape.last() else {
            // Empty shape? Must be a scalar character.
            assert_eq!(elems.len(), 1);
            return vec![elems[0].fmt_grid(params)];
        };

        let f = |chunk: &[char]| -> Grid {
            let mut row = Vec::with_capacity(2 + str_len);
            row.push('"');
            for ch in chunk {
                row += CharFmt::new(*ch, true, false);
            }
            row.push('"');
            Grid::from_utf32(row)
        };
        elems.chunks_exact(str_len).map(f).collect()
    }
}

pub(crate) enum CharFmt {
    Printable(char),
    Escaped(char),
    Codepoint(u32),
}

#[inline]
fn hex(d: u8) -> char {
    char::from(b"0123456789abcdef"[d as usize])
}

impl CharFmt {
    #[must_use]
    pub fn new(ch: char, pretty: bool, scalar: bool) -> Self {
        use CharFmt::*;
        // Based on the private `char::escape_debug_esc` function in Rust's standard library.
        match ch {
            // Uiua-specific escapes
            char::MAX => Escaped('_'),
            WILDCARD_CHAR => Escaped('W'),
            EMPTY_CHAR if pretty => Escaped('∅'),
            TOMBSTONE_CHAR if pretty => Escaped('⊥'),
            ' ' if !pretty && scalar => Escaped('s'),
            // Kai likes unescaped quotes in pretty-printed strings ¯\_(ツ)_/¯
            '"' if !pretty && !scalar => Escaped('"'),

            // "Common" escapes found in most languages
            '\0' => Escaped('0'),
            '\t' => Escaped('t'),
            '\n' => Escaped('n'),
            '\r' => Escaped('r'),
            '\\' => Escaped('\\'),

            // ASCII fast path,
            // plus U+FF9E HALFWIDTH KATAKANA VOICED SOUND MARK
            // and U+FF9F HALFWIDTH KATAKANA SEMI-VOICED SOUND MARK
            // which should not be escaped despite being grapheme extenders.
            '\x20'..='\x7E' | '\u{FF9E}' | '\u{FF9F}' => Printable(ch),

            c if char_ext::is_unprintable(c) => Self::Codepoint(c as u32),
            c => Self::Printable(c),
        }
    }
}

impl std::ops::AddAssign<CharFmt> for String {
    fn add_assign(&mut self, rhs: CharFmt) {
        match rhs {
            CharFmt::Printable(p) => self.push(p),
            CharFmt::Escaped(e) => self.extend(['\\', e]),
            CharFmt::Codepoint(n) => {
                if let Ok(byte) = u8::try_from(n) {
                    *self += r"\x";
                    self.extend([byte >> 4, byte & 15].map(hex));
                } else if let Ok(short) = u16::try_from(n) {
                    *self += r"\u";
                    let [lo, hi] = short.to_le_bytes();
                    self.extend([hi >> 4, hi & 15, lo >> 4, lo & 15].map(hex));
                } else {
                    _ = write!(self, r"\u{{{n:x}}}");
                }
            }
        }
    }
}

impl std::ops::AddAssign<CharFmt> for Vec<char> {
    fn add_assign(&mut self, rhs: CharFmt) {
        match rhs {
            CharFmt::Printable(p) => self.push(p),
            CharFmt::Escaped(e) => self.extend(['\\', e]),
            CharFmt::Codepoint(n) => {
                if let Ok(n8) = u8::try_from(n) {
                    self.extend(br"\x".map(char::from));
                    self.extend([n8 >> 4, n8 & 15].map(hex));
                } else if let Ok(n16) = u16::try_from(n) {
                    let [lo, hi] = n16.to_le_bytes();
                    self.extend(br"\u".map(char::from));
                    self.extend([hi >> 4, hi & 15, lo >> 4, lo & 15].map(hex));
                } else {
                    self.extend(format!(r"\u{{{n:x}}}").chars());
                }
            }
        }
    }
}

mod char_ext {
    use icu_properties::props::*;

    #[inline]
    pub fn is_unprintable(c: char) -> bool {
        c.is_control()
            || is_private_use(c)
            || c.is_whitespace()
            || is_grapheme_extender(c)
            || is_default_ignorable(c)
            || is_format_control(c)
            || !is_assigned(c)
    }

    #[inline]
    pub const fn is_private_use(c: char) -> bool {
        matches!(c, '\u{E000}'..='\u{F8FF}' | '\u{F0000}'..='\u{FFFFD}' | '\u{100000}'..='\u{10FFFD}')
    }
    #[inline]
    pub fn is_grapheme_extender(c: char) -> bool {
        c > '\u{02FF}' && GraphemeExtend::for_char(c)
    }
    #[inline]
    pub fn is_default_ignorable(c: char) -> bool {
        c > '\u{AC}' && DefaultIgnorableCodePoint::for_char(c)
    }
    #[inline]
    pub fn is_format_control(c: char) -> bool {
        c > '\u{AC}' && GeneralCategory::for_char(c) == GeneralCategory::Format
    }
    #[inline]
    pub fn is_assigned(c: char) -> bool {
        match c {
            '\0'..='\u{377}' => true,
            '\u{378}'..='\u{3FFFD}' => GeneralCategory::for_char(c) != GeneralCategory::Unassigned,
            // Assigned character ranges in planes 4 and above, as of 2026-12-08
            '\u{E0001}'
            | '\u{E0020}'..='\u{E007F}'
            | '\u{E0100}'..='\u{E01EF}'
            | '\u{F0000}'..='\u{FFFFD}'
            | '\u{100000}'..='\u{10FFFD}' => true,
            _ => false,
        }
    }
}
