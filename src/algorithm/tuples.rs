use std::mem::take;

use ecow::EcoVec;
use uiua_parser::SubSide;

use crate::{
    Array, ArrayValue, Node, Ops, Primitive, SigNode, Uiua, UiuaResult, Value,
    algorithm::{ValueAcc, value_accs},
    empty_types::push_empty_rows_value,
    get_ops,
    grid_fmt::GridFmt,
    val_as_arr,
};

use super::{monadic::range, table::table_impl, validate_size};

pub fn tuples(ops: Ops, side: Option<SubSide>, env: &mut Uiua) -> UiuaResult {
    let [f] = get_ops(ops, env)?;
    if f.sig.args() > 1 && f.sig.outputs() > 1 {
        return Err(env.error(format!(
            "{}'s non-monadic function must have at most 1 output, \
            but its signature is {}",
            Primitive::Tuples.format(),
            f.sig
        )));
    } else if f.sig.args() > 1 && f.sig.outputs() == 0 {
        return Err(env.error(format!(
            "{}'s function must have 1 argument if it has 0 outputs, \
            but its signature is {}",
            Primitive::Tuples.format(),
            f.sig
        )));
    }
    match f.sig.args() {
        1 => tuple1(f, side, env)?,
        2 => tuple2(f, env)?,
        _ => {
            return Err(env.error(format!(
                "{}'s function must have 1 or 2 arguments, \
                but its signature is {}",
                Primitive::Tuples.format(),
                f.sig
            )));
        }
    }
    Ok(())
}

fn tuple1(f: SigNode, side: Option<SubSide>, env: &mut Uiua) -> UiuaResult {
    let outputs = f.sig.outputs();
    let mut xs = env.pop(1)?;
    // Trivial scalar case
    if xs.rank() == 0 {
        env.push(xs);
        return env.exec(f);
    }
    let mut results = value_accs(outputs, 0);
    let mut per_meta = xs.meta.take_per_meta();
    // Empty array case
    if xs.row_count() == 0 {
        xs.shape.prepend(0);
        if push_empty_rows_value(&f, [&xs], false, &mut per_meta, env) {
            return Ok(());
        }
        xs.shape.remove(0);
    }
    // Behavior dispatch
    env.without_fill(|env| -> UiuaResult {
        let r = xs.row_count();
        match side {
            Some(SubSide::Left) => {
                for n in 1..=r {
                    env.push(xs.slice_rows(0, n));
                    env.exec(f.clone())?;
                    for i in 0..outputs {
                        results[i].push(env.pop("tuples's function result")?, env)?;
                    }
                }
            }
            Some(SubSide::Right) => {
                for n in 0..r {
                    env.push(xs.slice_rows(n, r));
                    env.exec(f.clone())?;
                    for i in 0..outputs {
                        results[i].push(env.pop("tuples's function result")?, env)?;
                    }
                }
            }
            None => {
                let count = 2f64.powi(r as i32);
                if count.is_nan() {
                    return Err(env.error("Combinatorial explosion"));
                }
                if count > usize::MAX as f64 {
                    return Err(env.error(format!(
                        "{} tuples would be too many",
                        count.grid_string(false)
                    )));
                }
                let count = count as usize;
                let mut rows = Vec::new();
                let mut counts: Vec<usize> = (1..count).collect();
                counts.sort_by_key(|i| i.count_ones());
                // Special case empty
                env.push(xs.first_dim_zero());
                env.exec(f.clone())?;
                for i in 0..outputs {
                    results[i].push(env.pop("tuples's function result")?, env)?;
                }
                // Main loop
                for mut i in counts {
                    let mut j = 0;
                    while i != 0 {
                        if i & 1 == 1 {
                            rows.push(xs.row(j));
                        }
                        j += 1;
                        i >>= 1;
                    }
                    env.push(Value::from_row_values_infallible(take(&mut rows)));
                    env.exec(f.clone())?;
                    for i in 0..outputs {
                        results[i].push(env.pop("tuples's function result")?, env)?;
                    }
                }
            }
        }
        Ok(())
    })?;
    for results in results.into_iter().rev() {
        let mut val = results.finish();
        if xs.row_count() == 0 {
            val.pop_row();
        }
        env.push(val);
    }
    Ok(())
}

fn tuple2(f: SigNode, env: &mut Uiua) -> UiuaResult {
    let k = env.pop(1)?;
    let mut xs = env.pop(2)?;

    let is_scalar = xs.rank() == 0;
    let n = if is_scalar {
        xs.as_nat(env, "Tuples of scalar must be a natural number")?
    } else {
        xs.row_count()
    };

    let k = if k.as_num(env, None).is_ok_and(|k| k == f64::INFINITY) {
        n
    } else {
        let k = k.as_int(env, "Tuple size must be an integer or infinity")?;
        if k >= 0 {
            k.unsigned_abs()
        } else {
            n.saturating_sub(k.unsigned_abs())
        }
    };

    'blk: {
        let res = match f.node.as_slice() {
            [Node::Prim(Primitive::Lt, _)] => xs.choose(k, false, false, env)?,
            [Node::Prim(Primitive::Le, _)] => xs.choose(k, false, true, env)?,
            [Node::Prim(Primitive::Gt, _)] => xs.choose(k, true, false, env)?,
            [Node::Prim(Primitive::Ge, _)] => xs.choose(k, true, true, env)?,
            [Node::Prim(Primitive::Ne, _)] => xs.permute(k, env)?,
            [Node::Prim(Primitive::Eq | Primitive::Match, _)] if is_scalar => {
                let n = xs.as_nat(env, "Tuples of scalar must be a natural number")?;
                env.push(n);
                return Ok(());
            }
            [
                Node::Prim(Primitive::Pop, _),
                Node::Prim(Primitive::Pop, _),
                Node::Push(val, _),
            ] => {
                if let Ok(reps) = val.as_nat(env, None) {
                    if k > 2 && reps > 1 {
                        return Err(val
                            .as_bool(env, "tuples of 3 or more must return a boolean")
                            .unwrap_err());
                    }
                    if is_scalar {
                        ((n as f64).powi(k as i32) * reps as f64).into()
                    } else {
                        xs.permute_all(k, reps, env)?
                    }
                } else {
                    break 'blk;
                }
            }
            [Node::Prim(Primitive::Pop, _), Node::Prim(Primitive::Len, _)] => {
                if is_scalar {
                    ((n as f64).powi(k as i32)).into()
                } else {
                    xs.permute_all(k, 1, env)?
                }
            }
            _ => break 'blk,
        };
        env.push(res);
        return Ok(());
    }
    match k {
        0 if is_scalar => xs = 0.into(),
        0 => {
            xs = xs.first_dim_zero();
            xs.shape[0] = 1;
            xs.shape.insert(1, 0);
            xs.validate();
        }
        1 => {
            if is_scalar {
                xs = xs
                    .as_nat(env, "Tuples of scalar must be a natural number")?
                    .into();
            } else {
                xs.shape.insert(1, 1);
            }
        }
        2 => {
            let n = if is_scalar {
                xs.as_nat(env, "Tuples of scalar must be a natural number")?
            } else {
                xs.row_count()
            };
            let range: Value = range(&[n as isize], 0, false, env)?
                .map(Into::into)
                .unwrap_or_else(Into::into);
            env.push(range.clone());
            env.push(range);
            table_impl(f, env)?;
            let mut table = env.pop("table's function result")?;
            if table.rank() > 2 {
                return Err(env.error(format!(
                    "{}'s function must return a scalar, \
                    but the result is rank-{}",
                    Primitive::Tuples.format(),
                    table.rank() - 2
                )));
            }
            table.transpose();
            let table = table
                .as_natural_array(env, "tuples's function must return an array of naturals")?;
            if is_scalar {
                xs = table.data.into_iter().fold(0, usize::saturating_add).into();
            } else {
                let mut rows = ValueAcc::with_capacity(0);
                for (i, counts) in table.row_slices().enumerate() {
                    for (j, &count) in counts.iter().enumerate() {
                        for _ in 0..count {
                            rows.push(xs.row(i), env)?;
                            rows.push(xs.row(j), env)?;
                        }
                    }
                }
                xs = rows.finish();
                xs.shape[0] /= 2;
                xs.shape.insert(1, 2);
                xs.validate();
            }
        }
        k => {
            fn inner<T: Clone>(
                arr: &Array<T>,
                k: usize,
                f: SigNode,
                is_scalar: bool,
                scalar: UiuaResult<usize>,
                env: &mut Uiua,
            ) -> UiuaResult<Value>
            where
                Value: From<Array<T>>,
            {
                let mut data = EcoVec::new();
                let mut count = 0;
                let row_count = if is_scalar { scalar? } else { arr.row_count() };
                if is_scalar && row_count == 0 {
                    return Ok(0.into());
                }
                let mut curr = vec![0; k];
                let mut cache = vec![None; row_count * row_count];
                let row_len = arr.row_len();
                'outer: loop {
                    // println!("curr: {curr:?}");
                    let mut add_it = true;
                    'ij: for (ii, &i) in curr.iter().enumerate() {
                        for &j in curr.iter().skip(ii + 1) {
                            // println!("i: {i}, j: {j}");
                            let entry = &mut cache[i * row_count + j];
                            add_it &= match entry {
                                Some(pass) => *pass,
                                None => {
                                    env.push(i);
                                    env.push(j);
                                    env.exec(f.node.clone())?;
                                    let pass = env.pop("tuples's function result")?.as_bool(
                                        env,
                                        "tuples of 3 or more must return a boolean",
                                    )?;
                                    *entry = Some(pass);
                                    pass
                                }
                            };
                            if !add_it {
                                break 'ij;
                            }
                        }
                    }
                    if add_it {
                        if !is_scalar {
                            for &i in &curr {
                                data.extend_from_slice(&arr.data[i * row_len..][..row_len]);
                            }
                        }
                        count += 1;
                    }
                    // Increment curr
                    env.respect_execution_limit()?;
                    for i in (0..k).rev() {
                        if curr[i] == row_count - 1 {
                            curr[i] = 0;
                        } else {
                            curr[i] += 1;
                            continue 'outer;
                        }
                    }
                    break;
                }
                Ok(if is_scalar {
                    count.into()
                } else {
                    let mut shape = arr.shape.clone();
                    shape[0] = count;
                    shape.insert(1, k);
                    Array::new(shape, data).into()
                })
            }
            if xs.row_count() == 0 {
                env.push(if is_scalar {
                    0.into()
                } else {
                    xs.shape.insert(1, k);
                    xs
                });
                return Ok(());
            }
            let scalar = xs.as_nat(env, "Tuples of scalar must be a natural number");
            xs = val_as_arr!(&xs, |a| inner(a, k, f, is_scalar, scalar, env)?);
        }
    }
    env.push(xs);
    Ok(())
}

impl Value {
    /// `choose` all combinations of `k` rows from a value
    fn choose(self, k: usize, reverse: bool, same: bool, env: &Uiua) -> UiuaResult<Self> {
        if let Ok(n) = self.as_nat(env, None) {
            return Ok(combinations(n, k, same).into());
        }
        val_as_arr!(self, |a| a.choose(k, reverse, same, env).map(Into::into))
    }
    /// `permute` all combinations of `k` rows from a value
    fn permute(self, k: usize, env: &Uiua) -> UiuaResult<Self> {
        if let Ok(n) = self.as_nat(env, None) {
            return Ok(permutations(n, k).into());
        }
        val_as_arr!(self, |a| a.permute(k, env).map(Into::into))
    }
    fn permute_all(self, k: usize, reps: usize, env: &Uiua) -> UiuaResult<Self> {
        if let Ok(n) = self.as_nat(env, None) {
            return Ok((n as f64).powi(k as i32).into());
        }
        val_as_arr!(self, |a| a.permute_all(k, reps, env).map(Into::into))
    }
}

pub fn combinations(n: usize, k: usize, same: bool) -> f64 {
    let calc_n = if same { (n + k).saturating_sub(1) } else { n };
    if k > calc_n {
        return 0.0;
    }
    (1..=k.min(calc_n - k))
        .map(|i| (calc_n + 1 - i) as f64 / i as f64)
        .product::<f64>()
        .round()
}

fn permutations(n: usize, k: usize) -> f64 {
    if k > n {
        return 0.0;
    }
    (1..=n).rev().take(k).map(|i| i as f64).product()
}

impl<T: ArrayValue> Array<T> {
    /// `choose` all combinations of `k` rows from this array
    fn choose(&self, k: usize, rev: bool, same: bool, env: &Uiua) -> UiuaResult<Self> {
        if self.rank() == 0 {
            return Err(env.error("Cannot choose from scalar"));
        }
        let n = self.row_count();
        let mut shape = self.shape.clone();
        let combinations = combinations(n, k, same);
        if combinations.is_nan() {
            return Err(env.error("Combinatorial explosion"));
        }
        if combinations > usize::MAX as f64 {
            return Err(env.error(format!(
                "{} combinations would be too many",
                combinations.grid_string(false)
            )));
        }
        shape[0] = combinations.round() as usize;
        shape.insert(1, k);
        let elem_count = validate_size::<T>(shape.iter().copied(), env)?;
        let row_len = self.row_len();
        let at = |i| &self.data[i * row_len..][..row_len];
        Ok(match k {
            1 => Array::new(shape, self.data.clone()),
            _ if !same && n < k => Array::new(shape, []),
            _ if !same && n == k && rev => {
                let mut arr = self.clone();
                arr.reverse();
                Array::new(shape, arr.data)
            }
            _ if !same && n == k => Array::new(shape, self.data.clone()),
            _ if !same && n == k + 1 => {
                let mut data = EcoVec::with_capacity(elem_count);
                if rev {
                    for i in (0..n).rev() {
                        for (j, row) in self.row_slices().enumerate().rev() {
                            if i != j {
                                data.extend_from_slice(row);
                            }
                        }
                    }
                } else {
                    for i in (0..n).rev() {
                        for (j, row) in self.row_slices().enumerate() {
                            if i != j {
                                data.extend_from_slice(row);
                            }
                        }
                    }
                }
                Array::new(shape, data)
            }
            2 => {
                let mut data = EcoVec::with_capacity(elem_count);
                let mut add = |i, j| {
                    data.extend_from_slice(at(i));
                    data.extend_from_slice(at(j));
                };
                match (rev, same) {
                    (false, false) => (0..n - 1).for_each(|i| (i + 1..n).for_each(|j| add(i, j))),
                    (true, false) => (1..n).for_each(|i| (0..i).for_each(|j| add(i, j))),
                    (false, true) => (0..n).for_each(|i| (i..n).for_each(|j| add(i, j))),
                    (true, true) => (0..n).for_each(|i| (0..=i).for_each(|j| add(i, j))),
                }
                Array::new(shape, data)
            }
            3 => {
                let mut data = EcoVec::with_capacity(elem_count);
                let mut add = |i, j, k| {
                    data.extend_from_slice(at(i));
                    data.extend_from_slice(at(j));
                    data.extend_from_slice(at(k));
                };
                match (rev, same) {
                    (false, false) => (0..n - 2).for_each(|i| {
                        (i + 1..n - 1).for_each(|j| (j + 1..n).for_each(|k| add(i, j, k)))
                    }),
                    (true, false) => {
                        (2..n).for_each(|i| (1..i).for_each(|j| (0..j).for_each(|k| add(i, j, k))))
                    }
                    (false, true) => {
                        (0..n).for_each(|i| (i..n).for_each(|j| (j..n).for_each(|k| add(i, j, k))))
                    }
                    (true, true) => (0..n)
                        .for_each(|i| (0..=i).for_each(|j| (0..=j).for_each(|k| add(i, j, k)))),
                }
                Array::new(shape, data)
            }
            _ => {
                let mut data = EcoVec::with_capacity(elem_count);
                let mut stack = vec![(Vec::new(), 0)];
                if rev {
                    while let Some((curr, start)) = stack.pop() {
                        if curr.len() == k {
                            for &i in &curr {
                                data.extend_from_slice(at(n - 1 - i));
                            }
                            continue;
                        }
                        for i in start..n {
                            let mut curr = curr.clone();
                            curr.push(i);
                            stack.push((curr, i + !same as usize));
                        }
                    }
                } else {
                    while let Some((curr, start)) = stack.pop() {
                        if curr.len() == k {
                            for &i in &curr {
                                data.extend_from_slice(at(i));
                            }
                            continue;
                        }
                        for i in (start..n).rev() {
                            let mut curr = curr.clone();
                            curr.push(i);
                            stack.push((curr, i + !same as usize));
                        }
                    }
                }
                Array::new(shape, data)
            }
        })
    }
    /// `permute` all combinations of `k` rows from this array
    fn permute(self, k: usize, env: &Uiua) -> UiuaResult<Self> {
        if self.rank() == 0 {
            return Err(env.error("Cannot permute scalar"));
        }
        let n = self.row_count();
        let mut shape = self.shape.clone();
        let permutations = permutations(n, k);
        if permutations.is_nan() {
            return Err(env.error("Combinatorial explosion"));
        }
        if permutations > usize::MAX as f64 {
            return Err(env.error(format!(
                "{} permutations would be too many",
                permutations.grid_string(false)
            )));
        }
        shape[0] = permutations.round() as usize;
        shape.insert(1, k);
        if n < k {
            return Ok(Array::new(shape, []));
        }
        let elem_count = validate_size::<T>(shape.iter().copied(), env)?;
        let mut data = EcoVec::with_capacity(elem_count);
        let row_len = self.row_len();
        // It took me forever to find this algorithm
        let mut perm: Vec<usize> = (0..n).collect();
        let mut cycles: Vec<usize> = (n - k + 1..=n).rev().collect();
        for &i in &perm[..k] {
            data.extend_from_slice(&self.data[i * row_len..][..row_len]);
        }
        'outer: loop {
            for i in (0..k).rev() {
                cycles[i] -= 1;
                if cycles[i] == 0 {
                    perm[i..].rotate_left(1);
                    cycles[i] = n - i;
                } else {
                    let j = cycles[i];
                    perm.swap(i, n - j);
                    for &i in &perm[..k] {
                        data.extend_from_slice(&self.data[i * row_len..][..row_len]);
                    }
                    continue 'outer;
                }
            }
            break;
        }
        Ok(Array::new(shape, data))
    }
    fn permute_all(mut self, k: usize, reps: usize, env: &Uiua) -> UiuaResult<Self> {
        let n = self.row_count();
        if n == 0 {
            self.shape.insert(1, k);
            return Ok(self);
        }
        let permutations = (n as f64).powi(k as i32) * reps as f64;
        if permutations.is_nan() {
            return Err(env.error("Combinatorial explosion"));
        }
        if permutations > usize::MAX as f64 {
            return Err(env.error(format!(
                "{} permutations would be too many",
                permutations.grid_string(false)
            )));
        }
        let mut shape = self.shape.clone();
        shape[0] = permutations.round() as usize;
        shape.insert(1, k);
        let elem_count = validate_size::<T>(shape.iter().copied(), env)?;
        let mut data = EcoVec::with_capacity(elem_count);
        let row_len = self.row_len();
        let mut curr = vec![0; k];
        'outer: loop {
            for _ in 0..reps {
                for &i in &curr {
                    data.extend_from_slice(&self.data[i * row_len..][..row_len]);
                }
            }
            // Increment curr
            for i in (0..k).rev() {
                if curr[i] == n - 1 {
                    curr[i] = 0;
                } else {
                    curr[i] += 1;
                    continue 'outer;
                }
            }
            break;
        }
        Ok(Array::new(shape, data))
    }
}
