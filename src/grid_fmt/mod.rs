//! Pretty printing Uiua arrays

use std::{borrow::Cow, iter::repeat_n};

use ecow::EcoString;

use crate::{
    Primitive,
    algorithm::map::MapKeys,
    array::{Array, ArrayValue},
    boxed::Boxed,
    val_as_arr,
    value::Value,
};

mod metagrid;
mod scalar;
mod summary;

pub(crate) use metagrid::Grid;
use metagrid::{Line, Metagrid};
pub use summary::Summarize;
#[allow(
    unused_imports,
    reason = "used by unit tests + part of the Summarize trait's API"
)]
pub use summary::Summary;

pub(crate) use scalar::CharFmt;

#[derive(Debug, Clone, Copy)]
pub struct GridFmtParams {
    pub(crate) label: bool,
    pub(crate) depth: usize,
    /// Whether a box should be marked with a □ symbol.
    /// False only for the elements of an "ordinary" array, and therefore true for:
    /// - Scalar boxes
    /// - Values in a rank-1 map
    /// - Values in a rank-1 column within a struct-of-arrays
    ///
    /// It is also true inside higher-rank maps and SoAs, but in such cases,
    /// the values are still *arrays of* boxes, so there is no effect at this level of the structure.
    ///
    /// Inside an "ordinary" array, the symbol is considered redundant,
    /// as the parent array's usage of `{}`, `┘┌`, and/or `┼`
    /// will indicate that the elements are boxes.
    pub(crate) mark_boxes: bool,
    /// Whether elements of the array should be separated using a visible grid
    /// made of box drawing characters, instead of using whitespace.
    /// This is true for an array of boxes that will be formatted using multiple lines.
    pub(crate) box_grid_lines: bool,
    /// Whether borders, i.e. []/{}/╯╭/┘┌, should be omitted,
    /// even if the value would normally call for them.
    /// This is set to true for the elements of a box array if both:
    /// - The parent box array will be formatted using multiple lines
    /// - All non-scalar sibling boxes contain arrays of equal rank
    pub(crate) borderless_self: bool,
    pub(crate) borderless_elems: bool,
}

impl Default for GridFmtParams {
    fn default() -> Self {
        Self {
            label: true,
            depth: 0,
            mark_boxes: true,
            box_grid_lines: false,
            borderless_self: false,
            borderless_elems: false,
        }
    }
}

impl GridFmtParams {
    pub(crate) fn with_label(mut self, label: bool) -> Self {
        self.label = label;
        self
    }
}

pub trait GridFmt: Sized {
    /// Representation of an array with rank 1 and length 0
    const EMPTY_LIST: &'static str = "[]";
    /// Minimum amount of horizontal whitespace to insert between values.
    /// Higher-rank columns will use one additional space per rank.
    const SEPARATION: usize = 1;
    /// Whether to compress all items of a list when grid formatting
    const COMPRESS_LIST_GRID: bool = false;
    /// Whether to divide cells with box drawing lines when grid formatting
    const BOX_LINES: bool = false;
    /// Whether to allow list elements to be shown on the same line
    const LIST_SAME_LINE: bool = true;
    /// Whether the Display trait should format a rank 1 array as its verbatim contents
    const DISPLAY_LIST_TRANSPARENT: bool = false;
    /// How to align elements when formatting
    const ALIGNMENT: ElemAlign = ElemAlign::Left;

    fn fmt_grid(&self, params: GridFmtParams) -> Grid;
    fn grid_string(&self) -> String {
        self.fmt_grid(GridFmtParams::default()).flatten_to_string()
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
    fn type_marker(_grid: &Grid) -> Option<char> {
        None
    }
}

fn is_rank_homogenous(array: &Array<Boxed>) -> bool {
    let mut the_rank = None;
    for Boxed(elem) in array.elements() {
        if elem.rank() == 0 {
            continue;
        }
        if the_rank.is_some_and(|r| r != elem.rank()) {
            return false;
        }
        the_rank = Some(elem.rank());
    }
    true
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
                        // Hang on. Things that get a ¤ still may not result in multiline.
                        // let mut dims = val.shape.iter();
                        // match val {
                        //     Value::Char(_) => _ = dims.next_back(),
                        //     Value::Box(_) => return true,
                        //     _ => {}
                        // }
                        // if dims.skip_while(|&&d| d == 1).count() > 1 {
                        //     return true;
                        // }
                    }
                    let Value::Box(arr) = val else { return false };
                    arr.elements()
                        .any(|v| v.0.meta.label.is_some() || val_is_multiline(&v.0))
                }

                let box_grid_lines = !arr.is_map() && val_is_multiline(self);
                let borderless_elems = box_grid_lines && arr.rank() > 0 && is_rank_homogenous(arr);
                arr.fmt_grid(GridFmtParams {
                    depth: params.depth + 1,
                    mark_boxes: true,
                    box_grid_lines,
                    borderless_elems,
                    ..params
                })
            }
        }
    }
}

impl GridFmt for Boxed {
    const BOX_LINES: bool = true;
    const ALIGNMENT: ElemAlign = ElemAlign::DelimOrLeft(&[':', ' ']);
    const EMPTY_LIST: &'static str = "{}";

    fn fmt_grid(&self, params: GridFmtParams) -> Grid {
        let mut grid = self.0.fmt_grid(params);

        let symbol = if params.mark_boxes {
            // This is a box, and the parent structure (if any)
            // has not indicated that boxes should not be marked.
            Primitive::Box.glyph()
        } else if params.box_grid_lines
            && self.0.shape.is_empty()
            && !matches!(self.0, Value::Box(_) | Value::Char(_))
        {
            // When formatting a multi-line array of boxes,
            // an actual scalar may be easy to confuse for an array with 1 element,
            // especially if the borderless style is in effect.
            //
            // Characters and nested boxes already get @ and □ to disambiguate,
            // but other scalars will benefit from this indicator.
            //
            // This is technically only necessary when the parent array is rank-homogenous
            // (accessible here as params.borderless_self),
            // but it is probably less confusing to use the marker more consistently.
            Some('∙')
        } else {
            // There is already sufficient contextual information
            // to indicate that this value is a box, so no additional symbol is needed.
            None
        };
        if let Some(symbol) = symbol {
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
                || val.requires_summary()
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
        let mut decor = DecorationParams {
            border: false,
            single_line: true,
            rank: self.rank(),
            boxes: T::BOX_LINES,
            summary: false,
            marker: None,
            label: None,
            handle_kind: None,
            fix_amount: 0,
        };
        if params.label {
            decor.label = self.meta.label.as_deref();
            decor.handle_kind = self.meta.handle_kind.as_ref();
            if decor.label.is_some() || decor.handle_kind.is_some() {
                decor.single_line &= !params.box_grid_lines;
            }
        }

        let grid = if let Some(pointer) = self.meta.pointer.as_ref() {
            fmt_ffi(pointer)
        } else if let Some(scalar) = self.as_scalar() {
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
            Grid::from_utf8(T::EMPTY_LIST)
        } else {
            let is_summary = self.requires_summary();
            decor.summary = is_summary;

            decor.border = if params.borderless_self {
                false
            } else if T::COMPRESS_LIST_GRID && !is_summary {
                self.rank() >= 2
            } else {
                self.rank() >= 1
            };
            decor.single_line &= T::LIST_SAME_LINE;
            decor.single_line &= !params.box_grid_lines;
            decor.single_line &= self.rank() == 1;

            if params.borderless_self && !T::BOX_LINES && self.rank() > 1 {
                let mut dims = self.shape.iter();
                if T::COMPRESS_LIST_GRID {
                    dims.next_back();
                }
                decor.fix_amount = dims.take_while(|d| **d == 1).count();
            }

            let elem_params = GridFmtParams {
                borderless_self: params.borderless_elems,
                borderless_elems: false,
                ..params
            };
            let metagrid = if let Some(keys) = &self.meta.map_keys {
                fmt_map(self, keys, elem_params)
            } else if let Some(rows) = T::soa_rows(self) {
                fmt_soa(&rows)
            } else {
                fmt_array(self, elem_params)
            };

            metagrid.flatten()
        };

        decor.single_line &= grid.len_0() == 1;
        decor.marker = T::type_marker(&grid);
        decorate_grid(grid, &decor)
    }
}

#[derive(Debug)]
struct DecorationParams<'a> {
    border: bool,
    single_line: bool,
    rank: usize,
    boxes: bool,
    summary: bool,
    marker: Option<char>,
    label: Option<&'a str>,
    handle_kind: Option<&'a crate::HandleKind>,
    fix_amount: usize,
}

fn decorate_grid(mut grid: Grid, p: &DecorationParams<'_>) -> Grid {
    let brackets = match (p.single_line, p.boxes) {
        (true, false) => ('[', ']'),
        (true, true) => ('{', '}'),
        (false, false) => ('╭', '╯'),
        (false, true) => ('┌', '┘'),
    };

    if p.single_line {
        assert_eq!(grid.len_0(), 1);
        let row = &mut grid.0[0];

        if let Some(marker) = p.marker {
            if p.rank == 0 {
                row.push(marker);
            } else {
                row.splice(..0, [marker, ' ']);
            }
        }
        if p.border {
            row.insert(0, brackets.0);
            row.push(brackets.1);
        }
        if let Some(handle_kind) = p.handle_kind {
            row.splice(..0, handle_kind.to_string().chars());
            row.insert(0, '(');
            row.push(')');
        }
        if let Some(label) = p.label {
            row.splice(..0, [label, ": "].iter().flat_map(|s| s.chars()));
        }
    } else if p.border {
        // The decoration process can be thought of as using five regions:
        // AAAAA
        // BXXXC
        // BXXXC
        // DDDDD

        // Region X: array contents, padded to match region B's height if necessary
        let n = p.rank.saturating_sub(1);
        let mut height = grid.len_0();
        if !p.summary {
            height = height.max(n);
            grid.ensure_height(height, true);
        }

        // Region C: empty space
        let mut side = Grid::from_scalar_shape(' ', (height, 2));
        grid.append_1(side.clone());

        // Region B: a dashed line indicating rank
        if !p.summary {
            for row in side.rows_mut().take(n) {
                row[0] = '╷';
            }
        }
        grid = side.join_1(grid);

        // Region D: blank except for the bottom right border corner
        let mut bottom_line = vec![' '; grid.len_1()];
        *bottom_line.last_mut().unwrap() = brackets.1;
        grid.push(bottom_line);

        // Region A: top left border corner, disambiguating type marker, and label
        let mut top_line = vec![brackets.0, '─'];
        if let Some(marker) = p.marker {
            top_line.push(marker);
        }
        if let Some(label) = p.label {
            top_line.push(' ');
            top_line.extend(label.chars());
        }
        grid.0.insert(0, top_line);
        grid.align_left(grid.len_1());
    } else {
        if let Some(marker) = p.marker {
            let mut side = Grid::from_scalar_shape(' ', (grid.len_0(), 2));
            side.0[0][0] = marker;
            grid = side.join_1(grid);
        }
        if let Some(label) = p.label {
            grid.0.insert(0, label.chars().collect());
            grid.align_left(grid.len_1());
        }
    }

    if p.fix_amount > 0 {
        for row in grid.rows_mut() {
            row.extend(repeat_n(' ', p.fix_amount));
            row.rotate_right(p.fix_amount);
        }
        for i in 0..p.fix_amount {
            grid.0[0][i] = Primitive::Fix.glyph().unwrap();
        }
    }

    assert!(grid.is_rectangular());
    grid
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

    fn requires_summary(&self) -> bool {
        <T as Summarize>::requires_summary(self)
    }

    fn type_marker(&self, grid: &Grid) -> Option<char> {
        T::type_marker(grid)
    }

    pub(crate) fn grid_string(&self, label: bool) -> String {
        self.fmt_grid(GridFmtParams::default().with_label(label))
            .flatten_to_string()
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

    fn requires_summary(&self) -> bool {
        val_as_arr!(self, Array::requires_summary)
    }

    pub(crate) fn grid_string(&self, label: bool) -> String {
        self.fmt_grid(GridFmtParams::default().with_label(label))
            .flatten_to_string()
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

    params.mark_boxes = false;
    if rank == 0 {
        return Metagrid::from_scalar(data[0].fmt_grid(params));
    }

    if array.requires_summary()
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

    if T::BOX_LINES && params.box_grid_lines {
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

fn fmt_mapling<T: GridFmt>(scalar: &T, key: &Value, params: GridFmtParams) -> Grid {
    let key_grid = key.fmt_grid(params);
    let mut val_grid = scalar.fmt_grid(params);
    if let Some(marker) = T::type_marker(&val_grid) {
        val_grid.0[0].push(marker);
    }
    let mut metagrid = Metagrid::from_row(vec![key_grid, Grid::from_utf8(" → "), val_grid]);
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

fn fmt_soa(arrays: &[(&EcoString, &Value)]) -> Metagrid {
    let mut metagrid = arrays
        .iter()
        .map(|(_, a)| val_as_arr!(a, fmt_soa_column))
        .reduce(Metagrid::join_1)
        .unwrap_or_default();

    let mut labels_row = arrays
        .iter()
        .map(|a| Grid::from_utf8(a.0))
        .collect::<Vec<_>>();

    for x in 0..metagrid.len_1() {
        let mut marker = None;
        for grid in metagrid.column(x) {
            marker = val_as_arr!(arrays[x].1, |arr| arr.type_marker(grid));
            if marker.is_none() {
                // A column only needs a grid marker if NONE of the data
                // in that column disambiguates the datatype.
                break;
            }
        }
        if let Some(marker) = marker {
            labels_row[x].0[0].splice(..0, [marker, ' ']);
        }
    }

    let label_widths = labels_row.iter().map(Grid::len_1).collect::<Vec<usize>>();
    let data_widths = (0..metagrid.len_1())
        .map(|x| metagrid.column(x).map(Grid::len_1).max().unwrap_or(0))
        .collect::<Vec<usize>>();

    metagrid.0.insert(0, labels_row);

    metagrid.align_cells(|x| {
        if data_widths[x] > label_widths[x] {
            ElemAlign::Center
        } else {
            arrays[x].1.alignment()
        }
    });

    add_soa_dividers(&mut metagrid);
    metagrid
}

fn fmt_soa_column<T: ArrayValue>(array: &Array<T>) -> Metagrid
where
    Value: From<Array<T>>,
{
    let params = GridFmtParams::default();
    match array.rank() {
        0 => Metagrid::new(), // unreachable
        1 => {
            let rows = array.elements().map(|v| vec![v.fmt_grid(params)]).collect();
            let mut metagrid = Grid(rows);
            metagrid.align_cells(|_| T::ALIGNMENT);
            metagrid
        }
        2 if !T::COMPRESS_LIST_GRID && !T::BOX_LINES => {
            // One grid per value
            let mut initial_metagrid = Metagrid::new();
            for val_row in array.row_slices() {
                let meta_row = val_row.iter().map(|v| v.fmt_grid(params)).collect();
                initial_metagrid.push(meta_row);
            }
            for row in initial_metagrid.rows_mut() {
                if row.len() == 1 {
                    row.insert(0, Grid::from_scalar(Primitive::Fix.glyph().unwrap()));
                } else {
                    for x in (1..row.len()).rev() {
                        row.insert(x, Grid::from_scalar(' '));
                    }
                }
            }
            initial_metagrid.align_cells(|_| T::ALIGNMENT);
            // One grid per row
            let condensed_rows = initial_metagrid
                .0
                .into_iter()
                .map(|row| row.into_iter().reduce(Grid::join_1).unwrap_or_default())
                .map(|grid| vec![grid])
                .collect();
            Grid(condensed_rows)
        }
        _ => {
            let mut metagrid = Metagrid::new();
            for sub_array in array.rows() {
                metagrid.push(vec![Value::from(sub_array).fmt_grid(params)]);
            }
            metagrid.align_cells(|_| ElemAlign::Left);
            metagrid
        }
    }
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
