//! Code for dyadic search functions

use std::{cell::LazyCell, cmp::Ordering};

use ecow::{EcoVec, eco_vec};
use rapidhash::{HashMapExt, HashSetExt, RapidHashMap, RapidHashSet};

use crate::{
    Shape, Uiua, UiuaResult,
    algorithm::{max_shape, validate_size},
    array::*,
    context::FillValue,
    cowslice::cowslice,
    value::Value,
};

use super::ArrayCmpSlice;

impl Value {
    /// Check which rows of another value are `member`s of this one
    pub fn memberof(&self, elems: &Self, env: &Uiua) -> UiuaResult<Self> {
        self.generic_bin_ref(
            elems,
            |a, b| a.memberof(b, env).map(Into::into),
            |a, b| {
                if a.rank() == 1 && b.rank() > 0 {
                    // Haystack is a byte vector
                    let mut map = [false; 256];
                    for &byte in &a.data {
                        map[byte as usize] = true;
                    }
                    let data: EcoVec<u8> = (b.data.iter())
                        .map(|&byte| map[byte as usize] as u8)
                        .collect();
                    let mut arr = Array::new(b.shape.clone(), data);
                    arr.meta.flags.insert(ArrayFlags::BOOLEAN);
                    return Ok(arr.into());
                }
                a.memberof(b, env).map(Into::into)
            },
            |a, b| a.memberof(b, env).map(Into::into),
            |a, b| a.memberof(b, env).map(Into::into),
            |a, b| a.memberof(b, env).map(Into::into),
            |a, b| {
                env.error(format!(
                    "Cannot look for members of {} array in {} array",
                    a.type_name(),
                    b.type_name(),
                ))
            },
        )
    }
}

impl<T: ArrayValue> Array<T> {
    /// Check which rows of another array are `member`s of this one
    pub fn memberof(&self, elems: &Self, _env: &Uiua) -> UiuaResult<Array<u8>> {
        let of = self;
        let mut arr = if elems.rank() < of.rank() {
            let depth = of.rank() - elems.rank() - 1;
            let mut shape = Shape::from(&of.shape[..depth]);
            if !of.shape.ends_with(&elems.shape) {
                let data = eco_vec![0; shape.elements()];
                return Ok(Array::new(shape, data));
            }
            // Empty search groups stop at the first empty outer axis.
            if let Some(axis) = shape.iter().position(|&dim| dim == 0) {
                shape.truncate(axis + 1);
            }
            let row_count = of.shape[depth];
            let row_len = elems.element_count();
            let sorted = depth == 0 && of.meta.is_sorted_up();
            let elems_slice = ArrayCmpSlice(elems.data.as_slice());
            let mut data = EcoVec::with_capacity(shape.elements());
            for group in 0..shape.elements() {
                let start = group * row_count * row_len;
                let row = |i| &of.data[start + i * row_len..start + (i + 1) * row_len];
                let found = if sorted && row_count > 0 {
                    // Binary search
                    let mut l = 0;
                    let mut r = row_count - 1;
                    let mut found = false;
                    while l <= r {
                        let mid = l + (r - l) / 2;
                        match ArrayCmpSlice(row(mid)).cmp(&elems_slice) {
                            Ordering::Equal => {
                                found = true;
                                break;
                            }
                            Ordering::Less => l = mid + 1,
                            Ordering::Greater if mid == 0 => break,
                            Ordering::Greater => r = mid - 1,
                        }
                    }
                    found
                } else {
                    // Linear search
                    elems.meta.map_keys.is_none()
                        && elems.meta.pointer.is_none()
                        && (0..row_count).any(|i| ArrayCmpSlice(row(i)) == elems_slice)
                };
                data.push(found as u8);
            }
            Array::new(shape, data)
        } else {
            // Empty outer axes retain the full shape
            if elems.shape[..elems.rank() - of.rank()].contains(&0) {
                return Ok(Array::new(elems.shape.clone(), EcoVec::new()));
            }
            let shape = Shape::from(&elems.shape[..elems.rank() - of.rank().saturating_sub(1)]);
            let row_len: usize = elems.shape[shape.len()..].iter().product();
            let elem_rows =
                (0..shape.elements()).map(|i| &elems.data[i * row_len..(i + 1) * row_len]);
            let elems_have_wildcard = elems.data.iter().any(T::has_wildcard);
            let of_has_wildcard = LazyCell::new(|| of.data.iter().any(T::has_wildcard));
            let members = LazyCell::new(|| {
                let mut members = RapidHashSet::with_capacity(of.row_count());
                for row in of.row_slices() {
                    members.insert(ArrayCmpSlice(row));
                }
                members
            });
            let mut result_data = EcoVec::with_capacity(shape.elements());
            if elems_have_wildcard {
                for elem in elem_rows {
                    let is_member = if elem.iter().any(T::has_wildcard) || *of_has_wildcard {
                        of.row_slices()
                            .any(|row| ArrayCmpSlice(row) == ArrayCmpSlice(elem))
                    } else {
                        members.contains(&ArrayCmpSlice(elem))
                    };
                    result_data.push(is_member as u8);
                }
            } else if *of_has_wildcard {
                for elem in elem_rows {
                    let is_member = of
                        .row_slices()
                        .any(|row| ArrayCmpSlice(row) == ArrayCmpSlice(elem));
                    result_data.push(is_member as u8);
                }
            } else {
                let members = &*members;
                for elem in elem_rows {
                    let is_member = members.contains(&ArrayCmpSlice(elem));
                    result_data.push(is_member as u8);
                }
            }
            Array::new(shape, result_data)
        };
        arr.meta.flags.insert(ArrayFlags::BOOLEAN);
        Ok(arr)
    }
}

impl Value {
    /// Get the `index in` the rows of this value in another
    pub fn index_in(&self, haystack: &Value, env: &Uiua) -> UiuaResult<Value> {
        self.generic_bin_ref(
            haystack,
            |a, b| a.index_in(b, env).map(Into::into),
            |a, b| {
                if a.rank() == 1 && b.rank() > 0 {
                    // Haystack is a byte vector
                    let mut map = [None::<usize>; 256];
                    for (i, &byte) in a.data.iter().enumerate() {
                        map[byte as usize].get_or_insert(i);
                    }
                    let default = (env.ctx().scalar_fill::<f64>())
                        .map(|fv| fv.value)
                        .unwrap_or(a.row_count() as f64);
                    let data: EcoVec<f64> = (b.data.iter())
                        .map(|&byte| map[byte as usize].map_or(default, |i| i as f64))
                        .collect();
                    return Ok(Array::new(b.shape.clone(), data).into());
                }
                a.index_in(b, env).map(Into::into)
            },
            |a, b| a.index_in(b, env).map(Into::into),
            |a, b| a.index_in(b, env).map(Into::into),
            |a, b| a.index_in(b, env).map(Into::into),
            |a, b| {
                env.error(format!(
                    "Cannot look for indices of {} array in {} array",
                    a.type_name(),
                    b.type_name(),
                ))
            },
        )
    }
}

impl<T: ArrayValue> Array<T> {
    /// Get the `index of` the rows of this array in another
    #[allow(clippy::mut_range_bound)]
    pub fn index_in(&self, needle: &Array<T>, env: &Uiua) -> UiuaResult<Array<f64>> {
        let haystack = self;
        let fill = (env.ctx().scalar_fill::<f64>()).map(|fv| fv.value).ok();
        Ok(if needle.rank() < haystack.rank() {
            let depth = haystack.rank() - needle.rank() - 1;
            let mut shape = Shape::from(&haystack.shape[..depth]);
            if !haystack.shape.ends_with(&needle.shape) {
                let data = eco_vec![haystack.row_count() as f64; shape.elements()];
                return Ok(Array::new(shape, data));
            }
            // Empty search groups stop at the first empty outer axis.
            if let Some(axis) = shape.iter().position(|&dim| dim == 0) {
                shape.truncate(axis + 1);
            }
            let row_count = haystack.shape[depth];
            let row_len = needle.element_count();
            let default = fill.unwrap_or(row_count as f64);
            let sorted = depth == 0 && haystack.meta.is_sorted_up();
            let needle_slice = ArrayCmpSlice(needle.data.as_slice());
            let mut data = EcoVec::with_capacity(shape.elements());
            for group in 0..shape.elements() {
                let start = group * row_count * row_len;
                let row = |i| &haystack.data[start + i * row_len..start + (i + 1) * row_len];
                let index = if sorted {
                    // Binary search
                    let mut l = 0;
                    let mut r = row_count;
                    while l < r {
                        let mid = l + (r - l) / 2;
                        if ArrayCmpSlice(row(mid)) < needle_slice {
                            l = mid + 1;
                        } else {
                            r = mid;
                        }
                    }
                    (l < row_count && ArrayCmpSlice(row(l)) == needle_slice).then_some(l)
                } else {
                    // Linear search
                    (0..row_count).position(|i| ArrayCmpSlice(row(i)) == needle_slice)
                };
                data.push(index.map_or(default, |i| i as f64));
            }
            Array::new(shape, data)
        } else {
            let default = fill.unwrap_or(haystack.row_count() as f64);
            // Empty outer axes retain the full shape
            if needle.shape[..needle.rank() - haystack.rank()].contains(&0) {
                return Ok(Array::new(needle.shape.clone(), EcoVec::new()));
            }
            let shape =
                Shape::from(&needle.shape[..needle.rank() - haystack.rank().saturating_sub(1)]);
            let row_len: usize = needle.shape[shape.len()..].iter().product();
            let needle_rows =
                (0..shape.elements()).map(|i| &needle.data[i * row_len..(i + 1) * row_len]);
            let needle_has_wildcard = needle.data.iter().any(T::has_wildcard);
            let haystack_has_wildcard = LazyCell::new(|| haystack.data.iter().any(T::has_wildcard));
            let mut result_data = EcoVec::with_capacity(shape.elements());
            if !needle_has_wildcard && *haystack_has_wildcard {
                for elem in needle_rows {
                    let index = (haystack.row_slices())
                        .position(|row| ArrayCmpSlice(row) == ArrayCmpSlice(elem))
                        .map(|i| i as f64)
                        .unwrap_or(default);
                    result_data.push(index);
                }
            } else {
                let mut cache = RapidHashMap::with_capacity(if needle_has_wildcard {
                    0
                } else {
                    haystack.row_count()
                });
                let mut next = 0;
                'needle: for elem in needle_rows {
                    let elem_key = ArrayCmpSlice(elem);
                    if needle_has_wildcard {
                        if elem.iter().any(T::has_wildcard) || *haystack_has_wildcard {
                            let index = haystack
                                .row_slices()
                                .position(|row| ArrayCmpSlice(row) == elem_key)
                                .map_or(default, |i| i as f64);
                            result_data.push(index);
                            continue;
                        }
                        if cache.capacity() == 0 {
                            cache.reserve(haystack.row_count());
                        }
                    }
                    if let Some(i) = cache.get(&elem_key) {
                        result_data.push(*i as f64);
                    } else {
                        for i in next..haystack.row_count() {
                            let of_key = ArrayCmpSlice(haystack.row_slice(i));
                            cache.entry(of_key).or_insert(i);
                            if of_key == elem_key {
                                result_data.push(i as f64);
                                next = i + 1;
                                continue 'needle;
                            }
                        }
                        next = haystack.row_count();
                        result_data.push(default);
                    }
                }
            }
            Array::new(shape, result_data)
        })
    }
}

impl Value {
    /// Try to `find` this value in another
    pub fn find(&self, searched: &Self, env: &Uiua) -> UiuaResult<Self> {
        self.generic_bin_ref(
            searched,
            |a, b| a.find(b, env).map(Into::into),
            |a, b| a.find(b, env).map(Into::into),
            |a, b| a.find(b, env).map(Into::into),
            |a, b| a.find(b, env).map(Into::into),
            |a, b| a.find(b, env).map(Into::into),
            |a, b| {
                env.error(format!(
                    "Cannot find {} in {} array",
                    a.type_name(),
                    b.type_name()
                ))
            },
        )
    }
    /// Try to `mask` this value in another
    pub fn mask(&self, searched: &Self, env: &Uiua) -> UiuaResult<Self> {
        self.generic_bin_ref(
            searched,
            |a, b| a.mask(b, env),
            |a, b| a.mask(b, env),
            |a, b| a.mask(b, env),
            |a, b| a.mask(b, env),
            |a, b| a.mask(b, env),
            |a, b| {
                env.error(format!(
                    "Cannot mask {} in {} array",
                    a.type_name(),
                    b.type_name()
                ))
            },
        )
    }
}

impl<T: ArrayValue> Array<T> {
    /// Try to `find` this array in another
    pub fn find(&self, haystack: &Self, env: &Uiua) -> UiuaResult<Array<u8>> {
        let needle = self;
        let mut haystack = haystack;

        let mut local_searched: Self;
        let any_dim_greater = (needle.shape.iter().rev())
            .zip(haystack.shape.iter().rev())
            .any(|(a, b)| a > b);
        if needle.rank() > haystack.rank() || any_dim_greater {
            // Fill
            match env.ctx().scalar_fill() {
                Ok(fill) => {
                    let target_shape = max_shape(&haystack.shape, &needle.shape);
                    local_searched = haystack.clone();
                    local_searched.fill_to_shape(&target_shape, fill);
                    haystack = &local_searched;
                }
                Err(_) => {
                    let data = cowslice![0; haystack.element_count()];
                    let mut arr = Array::new(haystack.shape.clone(), data);
                    arr.meta.flags.insert(ArrayFlags::BOOLEAN);
                    return Ok(arr);
                }
            }
        }

        // Pad the shape of the searched-for array
        let mut searched_for_shape = needle.shape.clone();
        while searched_for_shape.len() < haystack.shape.len() {
            searched_for_shape.prepend(1);
        }

        // Calculate the pre-padded output shape
        let temp_output_shape: Shape = haystack
            .shape
            .iter()
            .zip(&searched_for_shape)
            .map(|(s, f)| s + 1 - f)
            .collect();

        let elem_count = validate_size::<T>(temp_output_shape.iter().copied(), env)?;
        let mut data = EcoVec::from_elem(0, elem_count);
        let data_slice = data.make_mut();

        if haystack.rank() == 1 {
            // Fast path for rank-1 arrays
            if let Some(first) = needle.data.first() {
                // The jump is the number of elements to skip forward on a failed partial match
                let jump = (needle.data.iter())
                    .skip(1)
                    .position(|d| d.array_eq(first))
                    .map_or(needle.data.len(), |i| i + 1);
                let mut i = 0;
                while i < haystack.data.len() + 1 - needle.data.len() {
                    if haystack.data[i].array_eq(first) {
                        if needle.data[1..]
                            .iter()
                            .zip(&haystack.data[i + 1..])
                            .all(|(a, b)| a.array_eq(b))
                        {
                            // All elements match
                            data_slice[i] = 1;
                            i += jump;
                        } else {
                            // Mismatch
                            i += 1;
                        }
                    } else {
                        // Mismatch
                        i += 1;
                    }
                }
            }
        } else {
            let mut corner = vec![0; haystack.shape.len()];
            let mut curr = vec![0; haystack.shape.len()];
            let mut k = 0;

            if haystack.shape.iter().all(|&d| d > 0) {
                'windows: loop {
                    // Reset curr
                    for i in curr.iter_mut() {
                        *i = 0;
                    }
                    // Search the window whose top-left is the current corner
                    'items: loop {
                        // Get index for the current item in the haystack
                        let mut searched_index = 0;
                        let mut stride = 1;
                        for ((c, i), s) in corner.iter().zip(&curr).zip(&haystack.shape).rev() {
                            searched_index += (*c + *i) * stride;
                            stride *= s;
                        }
                        // Get index for the current item in the searched-for array
                        let mut search_for_index = 0;
                        let mut stride = 1;
                        for (i, s) in curr.iter().zip(&searched_for_shape).rev() {
                            search_for_index += *i * stride;
                            stride *= s;
                        }
                        // Compare the current items in the two arrays
                        let same = if let Some(searched_for) = needle.data.get(search_for_index) {
                            haystack.data[searched_index].array_eq(searched_for)
                        } else {
                            false
                        };
                        if !same {
                            data_slice[k] = 0;
                            k += 1;
                            break;
                        }
                        // Go to the next item
                        for i in (0..curr.len()).rev() {
                            if curr[i] == searched_for_shape[i] - 1 {
                                curr[i] = 0;
                            } else {
                                curr[i] += 1;
                                continue 'items;
                            }
                        }
                        data_slice[k] = 1;
                        k += 1;
                        break;
                    }
                    // Go to the next corner
                    for i in (0..corner.len()).rev() {
                        if corner[i] == haystack.shape[i] - searched_for_shape[i] {
                            corner[i] = 0;
                        } else {
                            corner[i] += 1;
                            continue 'windows;
                        }
                    }
                    break;
                }
            }
        }
        let mut arr = Array::new(temp_output_shape, data);
        arr.fill_to_shape(
            &haystack.shape[..searched_for_shape.len()],
            FillValue::new(0, None),
        );
        arr.validate();
        arr.meta.flags.insert(ArrayFlags::BOOLEAN);
        Ok(arr)
    }
    /// Try to `mask` this array in another
    pub fn mask(&self, haystack: &Self, env: &Uiua) -> UiuaResult<Value> {
        let needle = self;
        if needle.rank() > haystack.rank() {
            return Err(env.error(format!(
                "Cannot look for rank {} array in rank {} array",
                needle.rank(),
                haystack.rank()
            )));
        }
        if (needle.shape.iter().rev())
            .zip(haystack.shape.iter().rev())
            .any(|(n, h)| n > h)
        {
            return Ok(Array::new(
                haystack.shape.clone(),
                eco_vec![0u8; haystack.element_count()],
            )
            .into());
        }
        let mut result_data = eco_vec![0.0; haystack.element_count()];
        let res = result_data.make_mut();

        if haystack.rank() == 1 {
            // Fast path for rank-1 arrays
            if !needle.data.is_empty() {
                let mut curr = 0;
                let mut i = 0;
                while i < haystack.data.len() + 1 - needle.data.len() {
                    if (needle.data.iter())
                        .zip(&haystack.data[i..])
                        .all(|(a, b)| a.array_eq(b))
                    {
                        curr += 1;
                        for j in i..i + needle.data.len() {
                            res[j] = curr as f64;
                        }
                        i += needle.data.len();
                    } else {
                        i += 1;
                    }
                }
            }
        } else {
            let needle_data = needle.data.as_slice();
            let mut needle_shape = needle.shape.clone();
            while needle_shape.len() < haystack.shape.len() {
                needle_shape.prepend(1);
            }
            let needle_elems = needle.element_count();
            let mut curr = Vec::new();
            let mut offset = Vec::new();
            let mut sum = vec![0; needle_shape.len()];
            let mut match_num = 0u64;
            for i in 0..res.len() {
                // Check if the needle matches the haystack at the current index
                haystack.shape.flat_to_dims(i, &mut curr);
                let mut matches = true;
                for j in 0..needle_elems {
                    needle_shape.flat_to_dims(j, &mut offset);
                    for ((c, o), s) in curr.iter().zip(&offset).zip(&mut sum) {
                        *s = *c + *o;
                    }
                    if (haystack.shape.dims_to_flat(&sum))
                        .is_none_or(|k| res[k] > 0.0 || !needle_data[j].array_eq(&haystack.data[k]))
                    {
                        matches = false;
                        break;
                    }
                }
                // Fill matches
                if matches {
                    match_num += 1;
                    for j in 0..needle_elems {
                        needle_shape.flat_to_dims(j, &mut offset);
                        for ((c, o), s) in curr.iter().zip(&offset).zip(&mut sum) {
                            *s = *c + *o;
                        }
                        let k = haystack.shape.dims_to_flat(&sum).unwrap();
                        res[k] = match_num as f64;
                    }
                }
            }
        }
        let mut val: Value = Array::new(haystack.shape.clone(), result_data).into();
        val.try_shrink();
        Ok(val)
    }
}
