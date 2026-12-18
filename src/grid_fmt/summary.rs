use super::{ElemAlign, Grid, GridFmt, Metagrid};
use crate::{Array, ArrayValue, Complex, Primitive, Shape, Value, val_as_arr};
use smallvec::SmallVec;
use std::num::NonZero;

#[derive(Debug, Clone, PartialEq)]
pub enum Summary {
    All(String),
    Multiset {
        pairs: Vec<(String, usize)>,
        mean: Option<String>,
    },
    Boxes {
        ranks: (usize, usize),
        shapes: (Shape, Shape),
        types: Vec<char>,
    },
    RangeMean {
        range: (String, String),
        mean: String,
    },
    RangeMeanWithNans {
        range: (String, String),
        mean: String,
        nan_count: NonZero<usize>,
    },
    Text(Vec<(usize, &'static str, &'static str)>),
    #[cfg(feature = "ga")]
    Multivectors {
        dims: Vec<u8>,
        grades: Vec<usize>,
        flavors: Vec<crate::GaFlavor>,
        range: (String, String),
    },
}

impl Summary {
    pub fn range_mean<T: GridFmt, U: GridFmt>(range: (T, T), mean: U) -> Self {
        let range = (range.0.grid_string(false), range.1.grid_string(false));
        let mean = mean.grid_string(false);
        Self::RangeMean { range, mean }
    }

    pub fn range_mean_with_nans(range: (f64, f64), mean: f64, nan_count: usize) -> Self {
        let range = (range.0.grid_string(false), range.1.grid_string(false));
        let mean = mean.grid_string(false);
        if let Some(nan_count) = NonZero::new(nan_count) {
            Self::RangeMeanWithNans {
                range,
                mean,
                nan_count,
            }
        } else {
            Self::RangeMean { range, mean }
        }
    }

    pub fn multiset<T: ArrayValue>(elems: &[T]) -> Option<Self> {
        if elems.is_empty() {
            return None;
        }

        // Special comparison that doesn't treat wildcards as wildcards.
        // Without this, any wildcard will result in a Summary::All(W).
        fn eq<T: ArrayValue>(a: &T, b: &T) -> bool {
            a.has_wildcard() == b.has_wildcard() && T::array_eq(a, b)
        }

        // can be replaced with T::SUMMARY_MULTISET_MAX_DISTINCT on nightly compiler
        // but this is just a lower bound so it's ok
        const N: usize = 5;

        // Typically, one would use a BTreeMap here.
        // However, this function bails at a size limit that is expected to be very small.
        // So small, in fact, that a BTreeMap would only have one node anyway. (B = 6 -> node capacity = 11)
        // In addition, the usage of non-Ord keys (f64, Complex) would require a newtype.
        // This is plenty doable, but gets more annoying in a generic context.
        let mut pairs = SmallVec::<[(T, usize); N]>::new();
        for elem in elems.iter().cloned() {
            match pairs.iter().position(|p| eq(&p.0, &elem)) {
                Some(i) => pairs[i].1 += 1,
                None if pairs.len() >= T::UNIQUE_LIMIT => return None,
                None => pairs.push((elem, 1)),
            }
        }
        pairs.sort_unstable_by(|a, b| T::array_cmp(&a.0, &b.0));

        if let [(val, _)] = &pairs[..] {
            return Some(Self::All(val.grid_string(false)));
        }

        let mean = T::multiset_mean(&pairs);
        let pairs = pairs
            .into_iter()
            .map(|(val, count)| (val.grid_string(false), count))
            .collect();

        Some(Self::Multiset { pairs, mean })
    }

    pub fn to_grid(&self, multiline: bool) -> Grid {
        fn join<T: ToString>(delim: &str, iter: impl IntoIterator<Item = T>) -> String {
            iter.into_iter()
                .map(|v| v.to_string())
                .reduce(|a, b| a + delim + &b)
                .unwrap_or_default()
        }

        fn join_prefix<T: ToString>(
            prefix: impl ToString,
            delim: &str,
            iter: impl IntoIterator<Item = T>,
        ) -> String {
            iter.into_iter()
                .map(|v| v.to_string())
                .fold(prefix.to_string(), |a, b| a + delim + &b)
        }

        match self {
            Self::All(value) => Grid::from_utf8(&format!("all {value}")),
            Self::Multiset { pairs, mean } => {
                let [dedup, occ] = [Primitive::Deduplicate, Primitive::Occurrences]
                    .map(|p| p.glyph().unwrap())
                    .map(Grid::from_scalar);

                let mut value_summary = pairs
                    .iter()
                    .map(|p| Grid::from_utf8(&p.0))
                    .collect::<Vec<_>>();
                let mut count_summary = pairs
                    .iter()
                    .map(|p| Grid::from_utf8(&p.1.to_string()))
                    .collect::<Vec<_>>();

                value_summary.insert(0, dedup);
                count_summary.insert(0, occ);

                let [a, b] = [value_summary, count_summary].map(Metagrid::from_row);
                let mut metagrid = if multiline { a.join_0(b) } else { a.join_1(b) };

                metagrid.align_cells(|_| ElemAlign::Center);

                for row in metagrid.rows_mut() {
                    for x in (1..row.len()).rev() {
                        row.insert(x, Grid::from_scalar(' '));
                    }
                }

                let mut grid = metagrid.flatten();

                // μ is annoying and doesn't really conform to the grid,
                // so it gets added after the metagrid is flattened
                if let Some(mean) = mean {
                    let mut buf = mean.clone();
                    buf.insert_str(0, "μ ");
                    if multiline {
                        grid.push(buf.chars().collect());
                        grid.align_left(grid.len_1());
                    } else {
                        buf.insert(0, ' ');
                        grid.0[0].extend(buf.chars());
                    }
                }

                grid
            }
            Self::Boxes {
                ranks: (min_rank, max_rank),
                shapes: (min_shape, max_shape),
                types,
            } => {
                macro_rules! all_or_range {
                    ($label:literal, $min:ident, $max:ident) => {
                        if $min == $max {
                            (concat!("all ", $label), $min.to_string())
                        } else {
                            (concat!($label, "s"), format!("{}-{}", $min, $max))
                        }
                    };
                }

                let mut info = vec![];

                let ranks = (*min_rank, *max_rank);
                let shapes = (&min_shape[..], &max_shape[..]);

                if min_shape != max_shape && ranks != (1, 1) {
                    let rank_info = all_or_range!("rank", min_rank, max_rank);
                    info.push(rank_info);
                }

                let shape_info = match shapes {
                    ([], []) => ("all scalar", String::new()),
                    ([min_len], [max_len]) if ranks == (1, 1) => {
                        all_or_range!("length", min_len, max_len)
                    }
                    (_, _) => all_or_range!("shape", min_shape, max_shape),
                };
                info.push(shape_info);

                let type_info = match &types[..] {
                    [ty] => ("all type", ty.to_string()),
                    _ => ("types", join(" ", types)),
                };
                info.push(type_info);

                if multiline {
                    let f = |a: &str, b: &str| [a, " ", b].map(Grid::from_utf8).to_vec();
                    let mut metagrid = Grid(info.iter().map(|(a, b)| f(a, b)).collect());
                    metagrid.align_column(0, ElemAlign::Right);
                    metagrid.align_column(2, ElemAlign::Left);
                    metagrid.flatten()
                } else {
                    let f = |a: &str, b: &str| {
                        if b.is_empty() {
                            a.into()
                        } else {
                            format!("{a} {b}")
                        }
                    };
                    Grid::from_utf8(&join(", ", info.iter().map(|(a, b)| f(a, b))))
                }
            }
            Self::RangeMean { range, mean } => {
                Grid::from_utf8(&format!("{}-{} μ{}", range.0, range.1, mean))
            }
            Self::RangeMeanWithNans {
                range,
                mean,
                nan_count,
            } => {
                let stats = format_args!("{}-{} μ{}", range.0, range.1, mean);
                let s = if nan_count.get() == 1 {
                    format!("{stats} (1 nan)")
                } else {
                    format!("{stats} ({nan_count} nans)")
                };
                Grid::from_utf8(&s)
            }
            Self::Text(parts) => {
                if multiline {
                    let row = |(n, _, name): &(usize, &str, &str)| {
                        [&n.to_string(), " ", name].map(Grid::from_utf8).to_vec()
                    };
                    let mut metagrid = Grid(parts.iter().map(row).collect());
                    metagrid.align_column(0, ElemAlign::Right);
                    metagrid.align_column(2, ElemAlign::Left);
                    metagrid.flatten()
                } else {
                    let s = join(", ", parts.iter().map(|(n, name, _)| format!("{n} {name}")));
                    Grid::from_utf8(&s)
                }
            }
            #[cfg(feature = "ga")]
            Self::Multivectors {
                dims,
                grades,
                flavors,
                range: (min_mag, max_mag),
            } => {
                fn as_range<T: Copy + Into<usize>>(ns: &[T]) -> Option<(usize, usize)> {
                    // Multivector::summarize is expected to sort+dedup
                    assert!(ns.windows(2).all(|w| w[0].into() < w[1].into()));

                    let [first, last] = [ns.first()?, ns.last()?].map(|&n| n.into());
                    let is_range = last - first == ns.len();
                    is_range.then_some((first, last))
                }

                let dim_sum = match dims[..] {
                    [] => String::new(),
                    [dim] => format!("{dim}D"),
                    _ => match as_range(dims) {
                        Some((min, max)) => format!("{min}-{max}D"),
                        None => join(" ", dims.iter().map(|d| format!("{d}D"))),
                    },
                };
                let flavor_sum = match flavors[..] {
                    [] => String::new(),
                    [fl] => fl.to_string(),
                    _ => join("/", flavors),
                };
                let grade_sum = match grades[..] {
                    [] => "no grades".to_owned(),
                    [gr] => format!("grade {gr}"),
                    _ => match as_range(grades) {
                        Some((min, max)) => format!("grades {min}-{max}"),
                        None => join_prefix("grades", " ", grades),
                    },
                };

                let rows = [
                    dim_sum,
                    flavor_sum,
                    format!("({grade_sum})"),
                    format!("⌵{min_mag}-{max_mag}"),
                ];

                let mut grid = Grid::from_utf8_rows(rows.into_iter().filter(|s| !s.is_empty()));
                grid.align_center(grid.len_1());
                grid
            }
        }
    }
}

pub trait Summarize: Sized {
    /// The maximum rank allowed before a summary is required
    const RANK_LIMIT: usize = 8;
    /// The maximum element count allowed before a summary is required
    const COUNT_LIMIT: usize = 3600;
    /// The maximum unique element count allowed for a multiset summary
    const UNIQUE_LIMIT: usize = 5;

    /// Summarize the elements of an array of this type
    fn summarize(elems: &[Self]) -> Option<Summary>;
    /// Compute the mean of a dataset that has been condensed into a multiset.
    fn multiset_mean(_pairs: &[(Self, usize)]) -> Option<String> {
        None
    }

    /// Decide whether an array needs to be summarized.
    fn requires_summary(array: &Array<Self>) -> bool {
        array.rank() > Self::RANK_LIMIT
            || Self::total_element_count(&array.data, Self::COUNT_LIMIT) > Self::COUNT_LIMIT
    }

    /// Get the total number of scalars in an array, including both boxes and their contents.
    ///
    /// If the true count exceeds `limit`, then this function may return early
    /// with an underestimate that is still larger than `limit`.
    fn total_element_count(elems: &[Self], _limit: usize) -> usize {
        elems.len()
    }
}

impl Summarize for u8 {
    fn summarize(elems: &[Self]) -> Option<Summary> {
        if elems.is_empty() {
            return None;
        }
        if let Some(s) = Summary::multiset(elems) {
            return Some(s);
        }
        let mut min = u8::MAX;
        let mut max = 0;
        for &elem in elems {
            min = min.min(elem);
            max = max.max(elem);
        }
        assert_ne!(min, max, "Summary::multiset missed a sole unique value");
        let sum: u64 = elems.iter().map(|&e| e as u64).sum();
        let mean = (sum as f64) / (elems.len() as f64);
        Some(Summary::range_mean((min, max), round_sig_dec(mean, 4)))
    }
    fn multiset_mean(pairs: &[(Self, usize)]) -> Option<String> {
        let total: f64 = pairs.iter().map(|p| p.1 as f64).sum();
        let mut mu = 0.0;
        for &(val, count) in pairs {
            let proportion = count as f64 / total;
            mu += proportion * val as f64;
        }
        Some(round_sig_dec(mu, 4).grid_string(false))
    }
}

impl Summarize for f64 {
    fn summarize(elems: &[Self]) -> Option<Summary> {
        if elems.is_empty() {
            return None;
        }
        if let Some(s) = Summary::multiset(elems) {
            return Some(s);
        }

        let summary = FloatSummary::of(elems.iter().copied());
        let (min, max) = summary.range;
        assert_ne!(min, max, "Summary::multiset missed a sole unique value");

        Some(Summary::range_mean_with_nans(
            (round_sig_dec(min, 4), round_sig_dec(max, 4)),
            round_sig_dec(summary.mean, 4),
            summary.nan_count,
        ))
    }
    fn multiset_mean(pairs: &[(Self, usize)]) -> Option<String> {
        let total: f64 = pairs.iter().map(|p| p.1 as f64).sum();
        let mut mu = 0.0;
        for &(val, count) in pairs {
            if val.is_finite() {
                let proportion = count as f64 / total;
                mu += proportion * val;
            }
        }
        Some(round_sig_dec(mu, 4).grid_string(false))
    }
}

impl Summarize for Complex {
    fn summarize(elems: &[Self]) -> Option<Summary> {
        if elems.is_empty() {
            return None;
        }
        if let Some(s) = Summary::multiset(elems) {
            return Some(s);
        }

        let re_summary = FloatSummary::of(elems.iter().map(|elem| elem.re));
        let im_summary = FloatSummary::of(elems.iter().map(|elem| elem.im));
        let (re_min, re_max) = re_summary.range;
        let (im_min, im_max) = im_summary.range;
        assert_ne!(
            (re_min, im_min),
            (re_max, im_max),
            "Summary::multiset missed a sole unique value"
        );

        let c = |re, im| Complex::new(round_sig_dec(re, 3), round_sig_dec(im, 3));
        Some(Summary::range_mean(
            (c(re_min, im_min), c(re_max, im_max)),
            c(re_summary.mean, re_summary.mean),
        ))
    }
    fn multiset_mean(pairs: &[(Self, usize)]) -> Option<String> {
        let total: f64 = pairs.iter().map(|p| p.1 as f64).sum();
        let mut mu = Complex::default();
        for &(val, count) in pairs {
            let proportion = count as f64 / total;
            if val.re.is_finite() {
                mu.re += proportion * val.re;
            }
            if val.im.is_finite() {
                mu.im += proportion * val.im;
            }
        }
        mu.re = round_sig_dec(mu.re, 3);
        mu.im = round_sig_dec(mu.im, 3);
        Some(mu.grid_string(false))
    }
}

#[cfg(feature = "ga")]
impl Summarize for crate::Multivector {
    const COUNT_LIMIT: usize = 100;

    fn summarize(mvs: &[Self]) -> Option<Summary> {
        let mut dims = Vec::new();
        let mut flavors = Vec::new();
        let mut min_mag = 0f64;
        let mut max_mag = 0f64;
        let mut grades = Vec::new();
        for mv in mvs {
            dims.push(mv.dims().saturating_sub(mv.flavor.dim_adjustment()));
            dims.sort();
            dims.dedup();
            flavors.push(mv.flavor);
            flavors.sort();
            flavors.dedup();
            for (g, b) in mv.grades().enumerate() {
                if b.iter().any(|&b| b != 0.0) {
                    grades.push(g);
                }
            }
            grades.sort();
            grades.dedup();
            let mag = mv.magnitude();
            min_mag = min_mag.min(mag);
            max_mag = max_mag.max(mag);
        }
        let range = (min_mag.grid_string(false), max_mag.grid_string(false));
        Some(Summary::Multivectors {
            dims,
            grades,
            flavors,
            range,
        })
    }
}

impl Summarize for char {
    fn summarize(elems: &[Self]) -> Option<Summary> {
        if elems.is_empty() {
            return None;
        }
        if let Some(s) = Summary::multiset(elems) {
            return Some(s);
        }

        macro_rules! count {
            (|$c:ident| $(
                $part:ident = $e:expr;
            )*) => {$(
                let $part = elems.iter().filter(|$c| $e).count();
            )*};
        }

        count! {|c|
            lowercase = c.is_lowercase();
            uppercase = c.is_uppercase();
            writing = c.is_alphabetic() && !(c.is_lowercase() || c.is_uppercase());

            digit = c.is_ascii_digit();
            numeric = c.is_numeric() && !c.is_ascii_digit() && !c.is_alphabetic();

            punct = c.is_ascii_punctuation();
            whitespace = c.is_whitespace();
            control = c.is_control() && !c.is_whitespace();
            other = !(
                c.is_lowercase()
                || c.is_uppercase()
                || c.is_alphabetic()
                || c.is_numeric()
                || c.is_ascii_punctuation()
                || c.is_whitespace()
                || c.is_control()
            );
        }

        let all_counts = [
            lowercase, uppercase, writing, digit, numeric, punct, whitespace, control, other,
        ];
        assert_eq!(all_counts.into_iter().sum::<usize>(), elems.len());

        let parts = [
            (lowercase, "lower", "lowercase"),
            (uppercase, "upper", "uppercase"),
            (writing, "writing", "writing"),
            (numeric, "nums", "numbers"),
            (digit, "digits", "digits"),
            (punct, "punct", "punctuation"),
            (whitespace, "space", "whitespace"),
            (control, "ctrl", "control"),
            (other, "other", "other"),
        ];
        Some(Summary::Text(
            parts.into_iter().filter(|&(n, _, _)| n > 0).collect(),
        ))
    }
}

impl Summarize for crate::Boxed {
    const COUNT_LIMIT: usize = 7200;

    fn summarize(elems: &[Self]) -> Option<Summary> {
        if elems.is_empty() {
            return None;
        }

        let shapes = || elems.iter().map(|e| &e.0.shape);

        let min_rank = shapes().map(|s| s.rank()).min()?;
        let max_rank = shapes().map(|s| s.rank()).max()?;
        // if element count is equal, break ties with rank
        // if rank is also equal, break ties lexicographically
        let min_shape = shapes().min_by_key(|s| (s.elements(), s.rank(), *s))?;
        let max_shape = shapes().max_by_key(|s| (s.elements(), s.rank(), *s))?;

        let mut types = Vec::with_capacity(8);
        for elem in elems {
            // TODO: skip elements that can't return a domain symbol that isn't already in the list
            types.push(elem.0.domain_symbol());
            types.sort_unstable();
            types.dedup();
        }

        Some(Summary::Boxes {
            ranks: (min_rank, max_rank),
            shapes: (min_shape.clone(), max_shape.clone()),
            types,
        })
    }

    fn total_element_count(elems: &[Self], limit: usize) -> usize {
        let mut n = elems.len(); // Count each box as an element
        for elem in elems {
            if n > limit {
                break;
            }
            let elem_len = if elem.0.requires_summary() {
                // 1 for the box + 1 for its summarized contents, I guess?
                // Subject to change if anyone finds a pathological example of this working poorly
                1
            } else {
                // This box isn't summarized, so recurse into it
                val_as_arr!(&elem.0, |arr| Summarize::total_element_count(
                    &arr.data, limit
                ))
            };
            n = n.saturating_add(elem_len);
        }
        n
    }
}

/// Round to a number of significant decimal places
fn round_sig_dec(f: f64, n: i32) -> f64 {
    use std::f64::consts::{PI, TAU};
    if f.fract() == 0.0 || f.is_infinite() || [PI / 2.0, PI, TAU].contains(&f) {
        return f;
    }
    let mul = 10f64.powf(n as f64 - f.fract().abs().log10().ceil());
    (f * mul).round() / mul
}

struct FloatSummary {
    range: (f64, f64),
    mean: f64,
    nan_count: usize,
}

impl FloatSummary {
    fn of(elems: impl Iterator<Item = f64>) -> Self {
        let mut min = f64::INFINITY;
        let mut max = f64::NEG_INFINITY;
        let mut nan_count = 0;
        let mut mean = 0.0;
        let mut i = 0;
        let mut inf_balance = 0i64;
        for elem in elems {
            if elem.is_nan() {
                nan_count += 1;
                continue;
            }
            min = min.min(elem);
            max = max.max(elem);
            if elem.is_finite() {
                i += 1;
                mean += (elem - mean) / i as f64;
            } else {
                inf_balance += elem.signum() as i64;
            }
        }
        if inf_balance != 0 {
            mean = inf_balance.signum() as f64 * f64::INFINITY;
        }
        Self {
            range: (min, max),
            mean,
            nan_count,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn exclusive_text_categories() {
        let unicode = Vec::from_iter(char::MIN..=char::MAX);
        let summary = char::summarize(&unicode).unwrap();
        let Summary::Text(pairs) = summary else {
            panic!("Summarizing the entirety of Unicode produced {summary:?}")
        };
        let total_count = pairs.iter().map(|(n, ..)| n).sum::<usize>();
        assert_eq!(total_count, unicode.len());
    }
}
