//! Pretty printing Uiua arrays

use std::{
    any::TypeId,
    borrow::Cow,
    iter::{once, repeat_n},
    mem::take,
};

use ecow::EcoString;

use crate::{
    ArrayMeta, Complex, Primitive,
    algorithm::map::MapKeys,
    array::{Array, ArrayValue},
    boxed::Boxed,
    terminal_size, val_as_arr,
    value::Value,
};

mod metagrid;
mod scalar;
mod summary;

use metagrid::{Grid, Line, Metagrid};
pub use summary::Summarize;
#[allow(
    unused_imports,
    reason = "used by unit tests + part of the Summarize trait's API"
)]
pub use summary::Summary;

pub use scalar::format_char_inner_repr;

#[derive(Debug, Clone, Copy, Default)]
pub struct GridFmtParams {
    pub(crate) label: bool,
    pub(crate) depth: usize,
    pub(crate) parent_rank: usize,
    /// The maximum rank among sibling boxes within the parent box array.
    /// 0 if this array is not being formatted as a boxed child.
    pub(crate) max_boxed_rank: usize,
    /// The maximum length among sibling boxes within the parent box array.
    /// 0 if this array is not being formatted as a boxed child.
    pub(crate) max_boxed_len: usize,
    /// Whether this array is being formatted as one "cell" of a "struct of arrays".
    /// This is the case if all sibling boxes have labels, matching lengths, and no map keys.
    /// If so, the array being formatted is not actually the entire array, but one row of it.
    pub(crate) soa_row: bool,
    /// Whether multiline formatting should be used,
    /// even if this array can be formatted as one line.
    /// This is the case if any sibling boxes require multiline formatting.
    pub(crate) multiline: bool,
}

pub trait GridFmt: Sized {
    /// Delimiters for formatting
    const FORMAT_DELIMS: (&'static str, &'static str) = ("[", "]");
    /// Marker for empty lists in grid formatting
    const EMPTY_LIST_INNER: &'static str = "";
    /// Minimum amount of horizontal whitespace to insert between values.
    /// Higher-rank columns will use one additional space per rank.
    const SEPARATION: usize = 1;
    /// Delimiters for grid formatting
    const GRID_FMT_DELIMS: (char, char) = ('[', ']');
    /// Whether to compress all items of a list when grid formatting
    const COMPRESS_LIST_GRID: bool = false;
    /// Whether to divide cells with box drawing lines when grid formatting
    const BOX_LINES: bool = false;
    /// Whether to allow list elements to be shown on the same line
    const LIST_SAME_LINE: bool = true;
    /// The minimum number of elements that require a summary
    const SUMMARY_MIN_ELEMS: usize = 3600;
    /// How to align elements when formatting
    const ALIGNMENT: ElemAlign = ElemAlign::Left;
    /// The maximum number of distinct elements that can be summarized using the multiset format
    const SUMMARY_MULTISET_MAX_DISTINCT: usize = 5;

    fn fmt_grid(&self, params: GridFmtParams) -> Grid;
    fn grid_string(&self, label: bool) -> String {
        let mut s: String = self
            .fmt_grid(GridFmtParams {
                label,
                ..Default::default()
            })
            .rows()
            .flat_map(|row| row.iter().copied().chain(once('\n')))
            .collect();
        s.pop();
        s
    }
    /// Get SoA rows
    fn soa_rows(_arr: &Array<Self>) -> Option<Vec<(&EcoString, &Value)>> {
        None
    }
    /// Format several values into grids, to later be arranged into a Metagrid.
    /// For most types, this method just formats each scalar,
    /// but text arrays will group rank-1 subarrays into quoted strings.
    fn fmt_elems(elems: &[Self], _shape: &[usize], params: GridFmtParams) -> Vec<Grid> {
        elems.iter().map(|e| e.fmt_grid(params)).collect()
    }
}

impl GridFmt for Value {
    fn fmt_grid(&self, params: GridFmtParams) -> Grid {
        if params.depth > 100 {
            return Grid::from_scalar('…');
        }
        match self {
            Value::Num(n) => n.fmt_grid(params),
            Value::Byte(b) => b.fmt_grid(params),
            Value::Complex(c) => c.fmt_grid(params),
            Value::Char(c) => c.fmt_grid(params),
            #[cfg(feature = "ga")]
            Value::Mv(m) => m.fmt_grid(params),
            Value::Box(arr) => {
                fn val_is_multiline(val: &Value) -> bool {
                    if val.rank() > 1 {
                        return true;
                    }
                    match val {
                        Value::Box(arr) => (arr.data.iter())
                            .any(|Boxed(v)| v.meta.label.is_some() || val_is_multiline(v)),
                        _ => false,
                    }
                }
                let max_boxed_rank = arr.data.iter().map(|Boxed(v)| v.rank()).max().unwrap_or(0);
                arr.fmt_grid(GridFmtParams {
                    depth: params.depth + 1,
                    max_boxed_rank,
                    multiline: val_is_multiline(self),
                    max_boxed_len: (arr.data.iter())
                        .filter(|Boxed(v)| v.rank() == max_boxed_rank)
                        .map(|Boxed(v)| v.row_count())
                        .max()
                        .unwrap_or(0),
                    ..params
                })
            }
        }
    }
}

impl GridFmt for Boxed {
    const EMPTY_LIST_INNER: &'static str = "□";
    const BOX_LINES: bool = true;
    const SUMMARY_MIN_ELEMS: usize = 1000;
    const ALIGNMENT: ElemAlign = ElemAlign::DelimOrLeft(&[':', ' ']);
    const GRID_FMT_DELIMS: (char, char) = ('{', '}');

    fn fmt_grid(&self, params: GridFmtParams) -> Grid {
        let mut grid = self.0.fmt_grid(params);
        // println!(
        //     "  shape: {}, parent rank: {}, is box: {}",
        //     self.0.shape,
        //     params.parent_rank,
        //     matches!(self.0, Value::Box(_))
        // );
        if (params.soa_row || params.multiline || params.parent_rank == 0)
            && (params.parent_rank == 0
                || self.0.shape.is_empty() && !(matches!(self.0, Value::Box(_) | Value::Char(_))))
        {
            let symbol = if params.parent_rank == 0 {
                Primitive::Box.glyph().unwrap()
            } else {
                '∙'
            };
            match grid.len_0() {
                0 => {}
                1 => grid.0[0].insert(0, symbol),
                height => {
                    for (i, row) in grid.rows_mut().enumerate() {
                        let ch = if i == height / 2 { symbol } else { ' ' };
                        row.insert(0, ch);
                    }
                }
            }
        }
        grid
    }
    fn soa_rows(arr: &Array<Self>) -> Option<Vec<(&EcoString, &Value)>> {
        if arr.rank() != 1 {
            return None;
        }
        let mut rows = Vec::new();
        let mut len = None;
        for Boxed(val) in &arr.data {
            if val.rank() == 0
                || val.rank() == 1 && matches!(val, Value::Char(_))
                || value_requires_summary(val)
                || val.is_map()
            {
                return None;
            }
            let label = val.meta.label.as_ref()?;
            if *len.get_or_insert(val.row_count()) != val.row_count() {
                return None;
            }
            rows.push((label, val))
        }
        if rows.is_empty() {
            return None;
        }
        Some(rows)
    }
}

impl<T: GridFmt + ArrayValue> GridFmt for Array<T> {
    fn fmt_grid(&self, params: GridFmtParams) -> Grid {
        // println!(
        //     "shape: {}, box lines: {}, parent rank: {}, max boxed rank: {}, max boxed len: {}",
        //     self.shape,
        //     T::box_lines(),
        //     params.parent_rank,
        //     params.max_boxed_rank,
        //     params.max_boxed_len
        // );
        let mut outlined = false;
        let mut grid = if let Some(pointer) = self.meta.pointer.as_ref() {
            fmt_ffi(pointer)
        } else if let Some(scalar) = self.as_scalar() {
            let params = GridFmtParams {
                parent_rank: 0,
                ..params
            };
            if self.is_map() {
                let key = {
                    let mut iter = self.map_kv();
                    let kv = iter.next().expect("maplings should have exactly one key");
                    assert_eq!(iter.next(), None, "maplings should have exactly one key");
                    kv.0
                };
                fmt_mapling(scalar, &key, params)
            } else {
                scalar.fmt_grid(params)
            }
        } else if self.shape == [0] && !self.is_map() {
            fmt_empty_list::<T>()
        } else {
            let is_summary = requires_summary::<T>(&self.shape);

            let metagrid = if let Some(keys) = &self.meta.map_keys {
                fmt_map(self, keys, params)
            } else if let Some(rows) = T::soa_rows(self) {
                fmt_soa(&rows)
            } else {
                fmt_array(self, params)
            };

            let mut grid = metagrid.flatten();

            if should_outline::<T>(&params, self.rank())
                && !(params.label
                    && self.meta.label.is_some()
                    && self.rank() == 1
                    && params.parent_rank == 0
                    && params.max_boxed_rank > 0
                    && !T::COMPRESS_LIST_GRID)
            {
                outlined = true;
                let list_brackets = if is_summary || self.is_map() {
                    ('[', ']')
                } else {
                    T::GRID_FMT_DELIMS
                };
                outline_grid(
                    &mut grid,
                    &self.shape,
                    &params,
                    is_summary,
                    T::BOX_LINES,
                    T::COMPRESS_LIST_GRID,
                    list_brackets,
                );
            } else if !T::BOX_LINES && !is_summary {
                disambiguate_fixed(&mut grid, &self.shape, &params, T::COMPRESS_LIST_GRID)
            }
            grid
        };

        // Non-generic function to reduce size of monomophized function
        fn extras(
            grid: &mut Grid,
            shape: &[usize],
            meta: &ArrayMeta,
            params: GridFmtParams,
            outlined: bool,
            typ: TypeId,
        ) {
            if let Some(kind) = &meta.handle_kind
                && grid.len_0() == 1
            {
                let parts = [
                    Grid::from_utf8(&kind.to_string()),
                    Grid::from_scalar('('),
                    take(grid),
                    Grid::from_scalar(')'),
                ];
                *grid = parts.into_iter().reduce(Grid::join_1).unwrap();
            }

            let mut marker = None;
            if typ == TypeId::of::<Complex>() && !grid.cells().any(|&c| c == 'ℂ' || c == 'i') {
                marker = Some('ℂ');
            }
            #[cfg(feature = "ga")]
            if typ == TypeId::of::<crate::Multivector>()
                && !(grid.cells()).any(|c| *c == '𝕍' || crate::SUBSCRIPT_DIGITS.contains(c))
            {
                marker = Some('𝕍');
            }

            if let Some(marker) = marker {
                add_type_marker(grid, shape, marker, outlined);
            }
            if let Some(label) = meta.label.as_ref().filter(|_| params.label) {
                add_label(grid, params, label);
            }
            fit_to_terminal(grid, shape);
        }
        extras(
            &mut grid,
            &self.shape,
            &self.meta,
            params,
            outlined,
            TypeId::of::<T>(),
        );

        grid
    }
}

fn add_type_marker(grid: &mut Grid, shape: &[usize], marker: char, outlined: bool) {
    if shape.is_empty() {
        // 0ℂ
        grid.0[0].push(marker);
    } else if let [row] = &mut grid.0[..] {
        // if outlined:
        // [ℂ 0]
        // else:
        // ┌─
        // ╷ ℂ 0│
        //   ───┘
        //        ┘
        let i = outlined as usize;
        row.splice(i..i, [marker, ' ']);
    } else if outlined {
        // ╭─ℂ
        // ╷ 0
        //     ╯
        grid.0[0][2] = marker;
    } else {
        // ┌─
        //   ℂ 0 1│
        //     2 3│
        //          ┘
        let mut space = Grid::from_scalar_shape(' ', (grid.len_0(), 2));
        space.0[0][0] = marker;
        *grid = Grid::join_1(space, take(grid));
    }
}

fn add_label(grid: &mut Grid, params: GridFmtParams, label: &str) {
    if let [row] = &mut grid.0[..]
        && params.parent_rank == 0
    {
        // $foo: 0
        // $bar: [0]
        row.splice(0..0, label.chars().chain([':', ' ']));
    } else {
        let height = grid.len_0();
        let mut top_row = &mut grid.0[0];
        if height >= 2 && top_row.contains(&'┌') || top_row.contains(&'╭') {
            // ╭─ foo
            // ╷ 0
            //     ╯
            while top_row.ends_with(&[' ']) {
                top_row.pop();
            }
            top_row.push(' ');
        } else {
            // ┌─
            // ╷ foobar│
            //   0 1   │
            //   2 3   │
            //   ──────┘
            //           ┘
            grid.0.insert(0, vec![]);
            top_row = &mut grid.0[0];
        }
        top_row.extend(label.chars());
    }

    grid.align_left(grid.len_1());
}

fn fit_to_terminal(grid: &mut Grid, array_shape: &[usize]) {
    if cfg!(test) {
        return; // Pretty-printing unit tests shouldn't be sensitive to terminal size
    } else if grid.len_0() == 1 {
        return; // If the pretty-printed array is only a single row, then regular wrapping is fine
    }

    // TODO: user invocations of the `pretty` function should probably also bail,
    // but we have no idea whether the current pretty-print is from that or the interpreter.

    let max_width = terminal_size().map_or(1000, |(w, _)| w.saturating_sub(4).max(4));
    let desired_width = grid.len_1();
    if desired_width <= max_width {
        return; // We have enough space
    }

    if array_shape.len() == 1 && array_shape[0] > 1 {
        // The pretty-print may be multiline, but the actual value is a list, so we can wrap it ourselves
        wrap_grid(grid, max_width);
    } else {
        let diff = desired_width - max_width;
        // The value is a grid, so there isn't really a better option than just truncating
        for row in grid.rows_mut() {
            row.truncate(max_width);
            let last = row.last_mut().unwrap();
            if diff > 1 || !last.is_whitespace() {
                *last = '…';
            }
        }
    }
}

fn wrap_grid(grid: &mut Grid, max_width: usize) {
    let height = grid.len_0();
    let mut lines = vec![take(grid)];

    let mut ellipsis = Grid::from_scalar_shape('…', (height, 1));
    // This code mostly expects to be dealing with a multiline list,
    // so the top and bottom rows are going to be almost entirely blank
    ellipsis.0.first_mut().unwrap()[0] = ' ';
    ellipsis.0.last_mut().unwrap()[0] = ' ';

    while lines.last().unwrap().len_1() > max_width {
        let old_line = lines.last_mut().unwrap();
        let mut new_line = Grid::new();
        for row in old_line.rows_mut() {
            new_line.push(row.split_off(max_width - 1));
        }
        old_line.append_1(ellipsis.clone());
        lines.push(ellipsis.clone().join_1(new_line));
    }
    lines.last_mut().unwrap().align_left(max_width);
    *grid = lines.into_iter().reduce(Grid::join_0).unwrap();

    // Deduplicate completely-blank rows
    for y in (1..grid.len_0()).rev() {
        if grid.0[y - 1..=y].iter().flatten().all(|c| *c == ' ') {
            grid.0.remove(y);
        }
    }
}

impl<T: ArrayValue> Array<T> {
    /// Get a string representation of the shape of the array
    pub fn shape_string(&self) -> String {
        let base = shape_row(&self.shape, self.domain_symbol());

        let Some(keys) = &self.meta.map_keys else {
            return String::from_iter(base);
        };

        let mut keys_shape = keys.keys.shape.clone();
        if let Some(len) = keys_shape.first_mut() {
            *len = self.row_count();
        }

        shape_row(&keys_shape, keys.keys.domain_symbol())
            .into_iter()
            .chain([' ', '→', ' '])
            .chain(base)
            .collect()
    }

    /// Get a glyph indicating the domain of the array's elements
    pub fn domain_symbol(&self) -> char {
        T::domain_symbol(&self.data)
    }

    fn alignment(&self) -> ElemAlign {
        T::ALIGNMENT
    }
}

impl Value {
    /// Get a string representation of the shape of the value
    pub fn shape_string(&self) -> String {
        val_as_arr!(self, Array::shape_string)
    }

    /// Get a glyph indicating the domain of the value's array elements
    pub fn domain_symbol(&self) -> char {
        val_as_arr!(self, Array::domain_symbol)
    }

    fn alignment(&self) -> ElemAlign {
        val_as_arr!(self, Array::alignment)
    }
}

fn shape_row(shape: &[usize], symbol: char) -> Vec<char> {
    let mut shape_row = Vec::new();
    const MAX_RENDERED_RANK: usize = 40;
    if shape.len() <= MAX_RENDERED_RANK {
        for (i, dim) in shape.iter().enumerate() {
            if i > 0 {
                shape_row.extend("×".chars());
            }
            shape_row.extend(dim.to_string().chars());
        }
    } else {
        for dim in shape.iter().take(MAX_RENDERED_RANK / 2) {
            shape_row.extend(dim.to_string().chars());
            shape_row.extend("×".chars());
        }
        shape_row.extend([' ', '…', ' ']);
        for dim in shape.iter().rev().take(MAX_RENDERED_RANK / 2).rev() {
            shape_row.extend("×".chars());
            shape_row.extend(dim.to_string().chars());
        }
    }
    if !shape.is_empty() {
        shape_row.push(' ');
    }
    shape_row.push(symbol);
    shape_row
}

const MAX_RANK: usize = 8;

fn requires_summary<T: ArrayValue>(shape: &[usize]) -> bool {
    shape.iter().product::<usize>() > T::SUMMARY_MIN_ELEMS || shape.len() > MAX_RANK
}

fn value_requires_summary(val: &Value) -> bool {
    match val {
        Value::Byte(a) => requires_summary::<f64>(&a.shape),
        Value::Num(a) => requires_summary::<u8>(&a.shape),
        Value::Complex(a) => requires_summary::<Complex>(&a.shape),
        Value::Char(a) => requires_summary::<char>(&a.shape),
        Value::Box(a) => requires_summary::<Boxed>(&a.shape),
        #[cfg(feature = "ga")]
        Value::Mv(a) => requires_summary::<crate::Multivector>(&a.shape),
    }
}

/// Transform the data and shape of a Uiua array into a 2x2-dimensional Metagrid of text.
/// For the standard formatting style, this function is responsible for:
///  - deciding whether the datatype and rank call for a "pseudo-shape" that differs slightly from the actual shape
///  - making a summary, if appropriate
///  - iterating over the array's contents and formatting each scalar into a Grid
///  - reshaping the N-dimensional collection of formatted values into a 2-dimensional (meta)grid
///  - putting either whitespace or grid lines between elements
///  - ensuring the metagrid is meta-rectangular
fn fmt_array<T: ArrayValue>(array: &Array<T>, mut params: GridFmtParams) -> Metagrid {
    let data = &array.data;
    let shape = &array.shape;
    let rank = array.rank();

    if data.is_empty() {
        return Metagrid::from_scalar(Grid::from_utf32(shape_row(shape, T::SYMBOL)));
    }

    params.parent_rank = rank;
    if rank == 0 {
        return Metagrid::from_scalar(data[0].fmt_grid(params));
    }

    if requires_summary::<T>(shape)
        && let Some(summary) = T::summarize(data)
    {
        let shape_fmt = Grid::from_utf32(shape_row(shape, T::domain_symbol(data)));
        let multiline = rank > 1;
        let summary_fmt = summary.to_grid(multiline);
        let mut metagrid = Grid(if multiline {
            vec![vec![shape_fmt], vec![summary_fmt]]
        } else {
            vec![vec![shape_fmt, Grid::from_utf8(": "), summary_fmt]]
        });
        metagrid.align_cells(|_| ElemAlign::Center);
        return metagrid;
    }

    let mut layout_shape = Cow::Borrowed(shape);
    if !T::LIST_SAME_LINE && rank == 1 {
        // Rank-1 arrays of multivectors are arranged as if they have shape [n 1].
        layout_shape.to_mut().push(1);
    } else if T::COMPRESS_LIST_GRID && rank >= 1 {
        // Rank-1+ arrays of text are arranged with rank-1 subarrays "compressed" into strings.
        layout_shape.to_mut()[rank - 1] = 1;
    }

    let cells = T::fmt_elems(data, shape, params);
    assert_eq!(cells.len(), layout_shape.iter().product::<usize>());

    let mut iter = cells.into_iter();
    let mut metagrid = arrange_2d(&mut iter, &layout_shape);
    assert!(
        iter.next().is_none(),
        "arrange_2d did not consume entire iterator"
    );

    if T::BOX_LINES && (rank > 1 || params.multiline) {
        metagrid.align_cells(|_| T::ALIGNMENT);
        add_grid_dividers(&mut metagrid, &layout_shape);
    } else {
        add_grid_spacing(&mut metagrid, &layout_shape, T::SEPARATION);
        metagrid.align_cells(|_| T::ALIGNMENT);
    }

    metagrid
}

/// Given a linear sequence of values and the shape of a multidimensional array that they represent,
/// arrange the values in a 2-dimensional grid that visualizes the structure.
///
/// - A rank-0 shape yields a scalar value.
/// - A rank-1 shape yields a horizontal *row* of scalars.
/// - A rank-2 shape yields a vertical stack of rows, *i.e.*, a *grid* of scalars.
/// - A rank-3 shape yields a row of grids.
/// - A rank-4 shape yields a grid of grids.
/// - A rank-5 shape yields a row of grids of grids.
/// - And so on.
///
/// This is accomplished by recursively arranging the sub-arrays,
/// then combining the resulting grids either horizontally or vertically
/// depending on the rank of the current recursion level.
fn arrange_2d<T: Clone>(cells: &mut impl Iterator<Item = T>, shape: &[usize]) -> Grid<T> {
    match *shape {
        [] => return Grid::from_scalar(cells.next().unwrap()),
        [len] => return Grid::from_row(cells.take(len).collect()),
        [rows, cols] => return Grid((0..rows).map(|_| cells.take(cols).collect()).collect()),
        _ => {}
    }

    let mut metagrid = Grid::new();
    for _ in 0..shape[0] {
        let new_lane = arrange_2d(cells, &shape[1..]);
        if shape.len().is_multiple_of(2) {
            metagrid.append_0(new_lane);
        } else {
            if metagrid.is_empty() {
                metagrid.0.resize(new_lane.len_0(), vec![]);
            }
            metagrid.append_1(new_lane);
        }
    }

    metagrid
}

fn fmt_ffi(pointer: &crate::MetaPtr) -> Grid {
    let mut ffi_type = pointer.ty.to_string();
    if ffi_type.len() > 20 {
        ffi_type = "{…}".to_string();
    }
    let s = format!("0x{:x}: {}", pointer.ptr, ffi_type);
    Grid::from_utf8(&s)
}

fn fmt_empty_list<T: GridFmt>() -> Grid {
    let (left, right) = T::GRID_FMT_DELIMS;
    let inner = T::EMPTY_LIST_INNER;
    let mut row = vec![left];
    row.extend(inner.chars());
    row.push(right);
    Grid::from_utf32(row)
}

fn fmt_mapling<T: GridFmt>(scalar: &T, key: &Value, params: GridFmtParams) -> Grid {
    let mut metagrid = Metagrid::from_row(vec![
        key.fmt_grid(params),
        Grid::from_utf8(" → "),
        scalar.fmt_grid(params),
    ]);
    let height = metagrid.cells().map(|g| g.len_0()).max().unwrap();
    for grid in &mut metagrid.0[0] {
        grid.ensure_height(height, true);
    }
    metagrid.flatten()
}

fn fmt_map<T: ArrayValue>(array: &Array<T>, keys: &MapKeys, params: GridFmtParams) -> Metagrid {
    let mut metagrid = Metagrid::new();
    for (key, value) in array.map_kv() {
        let key = key.fmt_grid(params);
        let arrow = Grid::from_utf8(" → ");
        let value = value.fmt_grid(params);
        metagrid.push(vec![key, arrow, value]);
    }
    if metagrid.is_empty() {
        return fmt_empty_map(array, keys);
    }

    for row in metagrid.rows_mut() {
        let height = row.iter().map(|g| g.len_0()).max().unwrap();
        for grid in row {
            grid.ensure_height(height, true);
        }
    }

    metagrid.align_cells(|x| {
        if x == 0 {
            keys.keys.alignment()
        } else {
            T::ALIGNMENT
        }
    });

    metagrid
}

fn fmt_empty_map<T: ArrayValue>(array: &Array<T>, keys: &MapKeys) -> Metagrid {
    let mut keys_row_shape = keys.keys.shape.clone();
    keys_row_shape.make_row();
    let mut row = shape_row(&keys_row_shape, keys.keys.domain_symbol());
    row.extend([' ', '→', ' ']);
    let mut value_row_shape = array.shape.clone();
    value_row_shape.make_row();
    row.extend(shape_row(&value_row_shape, array.domain_symbol()));
    Metagrid::from_scalar(Grid::from_utf32(row))
}

fn fmt_soa(rows: &[(&EcoString, &Value)]) -> Metagrid {
    let mut metagrid = Metagrid::new();
    let mut labels_row = Vec::with_capacity(rows.len());
    for (label, _) in rows {
        labels_row.push(Grid::from_utf8(label));
    }
    metagrid.push(labels_row);
    let row_params = GridFmtParams {
        label: true,
        soa_row: true,
        ..Default::default()
    };
    for i in 0..rows[0].1.row_count() {
        let mut metarow = Vec::with_capacity(rows.len());
        for (_, val) in rows {
            metarow.push(val.row(i).fmt_grid(row_params));
        }
        metagrid.push(metarow);
    }

    // TODO: Should the data be aligned before adding the label row,
    // so that labels can be aligned separately in a second pass?
    metagrid.align_cells(|x| rows[x].1.alignment());
    add_soa_dividers(&mut metagrid);
    metagrid
}

fn add_grid_spacing(metagrid: &mut Metagrid, shape: &[usize], separation: usize) {
    for x in (1..metagrid.len_1()).rev() {
        let spacing = separation + count_dividers(x - 1, shape, 0);
        let g = Grid::from_scalar_shape(' ', (1, spacing));
        for meta_row in metagrid.rows_mut() {
            meta_row.insert(x, g.clone());
        }
    }
    for y in (1..metagrid.len_0()).rev() {
        let spacing = count_dividers(y - 1, shape, 1);
        if spacing == 0 {
            continue;
        }
        let g = Grid::from_scalar_shape(' ', (spacing, 1));
        metagrid.0.insert(y, vec![g; metagrid.len_1()]);
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ElemAlign {
    Center,
    Left,
    Right,
    DelimOrRight(&'static [char]),
    DelimOrLeft(&'static [char]),
}

fn add_grid_dividers(metagrid: &mut Metagrid, shape: &[usize]) {
    let (width, height) = (metagrid.len_1(), metagrid.len_0());

    let spacing = |i: usize, len: usize, parity: usize| {
        if i < len {
            return Line::set(count_dividers(i - 1, shape, parity));
        }

        // Determine whether the outermost axis (in each direction) has length 1.
        let mut axes = shape.iter().rev().skip(parity).step_by(2);
        if axes.next_back() == Some(&1) {
            // If so, that axis gets a trailing gridline to disambiguate.
            Line::trailing(axes.count())
        } else {
            &[]
        }
    };
    metagrid.add_dividers(|x| spacing(x, width, 0), |y| spacing(y, height, 1));
}

fn add_soa_dividers(metagrid: &mut Metagrid) {
    let width = metagrid.len_1();

    let col_spacing = |x| {
        if x < width {
            &[Line::Single]
        } else if x == 1 {
            Line::trailing(0)
        } else {
            &[]
        }
    };
    let row_spacing = |y| if y == 1 { &[Line::Single] } else { &[][..] };
    metagrid.add_dividers(col_spacing, row_spacing);
}

fn should_outline<T: ArrayValue>(params: &GridFmtParams, rank: usize) -> bool {
    if rank <= 1 && T::COMPRESS_LIST_GRID {
        // This is a string (or something with similar semantics). Strings always get quotes.
        true
    } else if params.soa_row {
        // If an SoA label row is to be printed, normal borders are not.
        false
    } else if params.parent_rank == 0 {
        // This array is not a child of some parent box array. It's being formatted normally.
        true
    } else if rank <= 1 && params.parent_rank == 1 && !params.multiline {
        // This is a scalar or list, and its parent is a list.
        true
    } else {
        if T::BOX_LINES {
            rank <= 1 && params.parent_rank <= 1
        } else {
            rank < params.max_boxed_rank
        }
    }
}

fn outline_grid(
    grid: &mut Grid,
    shape: &[usize],
    params: &GridFmtParams,
    is_summary: bool,
    box_lines: bool,
    compress_list_grid: bool,
    list_brackets: (char, char),
) {
    let rank = shape.len();
    let grid_row_count = grid.len_0();

    let force_multiline = params.multiline && !compress_list_grid;

    if grid_row_count == 1 && rank == 1 && !force_multiline {
        let grid = &mut grid.0;
        // TODO: this is a hack until responsibility for string quotes is properly figured out
        if list_brackets != ('"', '"') {
            grid[0].insert(0, list_brackets.0);
            grid[0].push(list_brackets.1);
        }
        if box_lines && shape[0] == 0 && params.parent_rank == 0 {
            grid[0].insert(1, Primitive::Box.glyph().unwrap());
        }
    } else {
        let apparent_rank = if is_summary { 1 } else { rank };
        // Add corners to non-vectors
        grid.ensure_height((grid.len_0() + 2).max(apparent_rank + 1), true);
        grid.ensure_width(grid.len_1() + 4, true);
        let grid = &mut grid.0;
        grid[0][0] = if box_lines { '┌' } else { '╭' };
        grid[0][1] = '─';
        for i in 0..apparent_rank.saturating_sub(1) {
            grid[i + 1][0] = '╷';
        }
        *grid.last_mut().unwrap().last_mut().unwrap() = if box_lines { '┘' } else { '╯' };
    }
}

fn disambiguate_fixed(
    grid: &mut Grid,
    shape: &[usize],
    params: &GridFmtParams,
    compress_list_grid: bool,
) {
    let mut fix_amount = shape.iter().take_while(|d| **d == 1).count();
    if fix_amount == 0 {
        return;
    }

    let rank = shape.len();

    let should_disambiguate = params.soa_row
        || (rank < params.max_boxed_rank || params.max_boxed_len == 1 || compress_list_grid)
            && params.max_boxed_rank != 1;

    if !should_disambiguate {
        return;
    }

    if compress_list_grid && fix_amount == rank {
        // Prefer e.g. "x" over ¤@x, ¤"x" over ¤¤@x, etc.
        fix_amount = fix_amount.saturating_sub(1);
    }

    for row in grid.rows_mut() {
        row.extend(repeat_n(' ', fix_amount));
        row.rotate_right(fix_amount);
    }
    for i in 0..fix_amount {
        grid.0[0][i] = Primitive::Fix.glyph().unwrap();
    }
}

/// Count how many dimensions the current meta-row or meta-column needs a divider for.
fn count_dividers(position: usize, shape: &[usize], parity: usize) -> usize {
    if shape.contains(&0) {
        return 0;
    }

    let dimensions = shape.iter().rev().skip(parity).step_by(2);

    let mut dividers: usize = 0;
    let mut product: usize = 1;
    for dimension in dimensions {
        if (position + 1).is_multiple_of(product) {
            dividers += 1;
        }
        product *= dimension;
    }
    dividers.saturating_sub(1)
}
