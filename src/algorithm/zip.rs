//! Algorithms for zipping modifiers

use std::{
    cell::RefCell,
    collections::HashMap,
    iter::repeat_n,
    mem::{swap, take},
    rc::Rc,
};

use ecow::{EcoVec, eco_vec};

use crate::{
    Array, ArrayValue, Boxed, ImplPrimitive, Node, Ops, PersistentMeta, Primitive, Shape, SigNode,
    Uiua, UiuaResult,
    algorithm::{pervade::bin_pervade_values, reduce, validate_size},
    cowslice::CowSlice,
    empty_types::push_empty_rows_value,
    get_ops, random, val_as_arr,
    value::Value,
};

use super::{FixedRowsData, MultiOutput, ValueAcc, fill_value_shapes, fixed_rows, value_accs};

pub(crate) type ValueMonFn = Rc<dyn Fn(Value, usize, &mut Uiua) -> UiuaResult<Value>>;
type ValueMon2Fn = Box<dyn Fn(Value, usize, &mut Uiua) -> UiuaResult<(Value, Value)>>;
type ValueDyFn = Box<dyn Fn(Value, Value, usize, &mut Uiua) -> UiuaResult<Value>>;

fn mon_fn(f: impl Fn(Value, usize, &mut Uiua) -> UiuaResult<Value> + 'static) -> ValueMonFn {
    Rc::new(move |v, d, env| f(v, d, env))
}

fn spanned_mon_fn(
    span: usize,
    f: impl Fn(Value, usize, &Uiua) -> UiuaResult<Value> + 'static,
) -> ValueMonFn {
    mon_fn(move |v, d, env| env.with_span(span, |env| f(v, d, env)))
}

fn spanned_mon2_fn(
    span: usize,
    f: impl Fn(Value, usize, &Uiua) -> UiuaResult<(Value, Value)> + 'static,
) -> ValueMon2Fn {
    Box::new(move |v, d, env| env.with_span(span, |env| f(v, d, env)))
}

fn prim_mon_fast_fn(prim: Primitive, span: usize) -> Option<ValueMonFn> {
    use Primitive::*;
    Some(match prim {
        Not => spanned_mon_fn(span, |v, _, env| Value::not(v, env)),
        Sign => spanned_mon_fn(span, |v, _, env| Value::sign(v, env)),
        Neg => spanned_mon_fn(span, |v, _, env| Value::neg(v, env)),
        Abs => spanned_mon_fn(span, |v, _, env| Value::abs(v, env)),
        Sqrt => spanned_mon_fn(span, |v, _, env| Value::sqrt(v, env)),
        Reciprocal => spanned_mon_fn(span, |v, _, env| Value::recip(v, env)),
        Exp => spanned_mon_fn(span, |v, _, env| Value::exp(v, env)),
        Sin => spanned_mon_fn(span, |v, _, env| Value::sin(v, env)),
        Cos => spanned_mon_fn(span, |v, _, env| Value::cos(v, env)),
        Tan => spanned_mon_fn(span, |v, _, env| Value::tan(v, env)),
        SinH => spanned_mon_fn(span, |v, _, env| Value::sinh(v, env)),
        CosH => spanned_mon_fn(span, |v, _, env| Value::cosh(v, env)),
        TanH => spanned_mon_fn(span, |v, _, env| Value::tanh(v, env)),
        Floor => spanned_mon_fn(span, |v, _, env| Value::floor(v, env)),
        Ceil => spanned_mon_fn(span, |v, _, env| Value::ceil(v, env)),
        Round => spanned_mon_fn(span, |v, _, env| Value::round(v, env)),
        Deshape => spanned_mon_fn(span, |mut v, d, _| {
            Value::deshape_depth(&mut v, d);
            Ok(v)
        }),
        Transpose => spanned_mon_fn(span, |mut v, d, _| {
            Value::transpose_depth(&mut v, d, 1);
            Ok(v)
        }),
        Reverse => spanned_mon_fn(span, |mut v, d, _| {
            Value::reverse_depth(&mut v, d);
            Ok(v)
        }),
        Classify => spanned_mon_fn(span, |v, d, _| Ok(v.classify_depth(d))),
        Fix => spanned_mon_fn(span, |mut v, d, _| {
            v.fix_depth(d);
            Ok(v)
        }),
        First => spanned_mon_fn(span, |v, d, env| v.first_depth(d, env)),
        Last => spanned_mon_fn(span, |v, d, env| v.last_depth(d, env)),
        Sort => spanned_mon_fn(span, |mut v, d, _| {
            v.sort_up_depth(d);
            Ok(v)
        }),
        Rise => spanned_mon_fn(span, |v, d, _| Ok(v.rise_depth(d).into())),
        Fall => spanned_mon_fn(span, |v, d, _| Ok(v.fall_depth(d).into())),
        _ => return None,
    })
}

fn replace_rand(v: &Value, d: usize) -> Value {
    let shape = &v.shape[..d.min(v.rank())];
    let elem_count: usize = shape.iter().product();
    let mut data = eco_vec![0.0; elem_count];
    for n in data.make_mut() {
        *n = random();
    }
    Array::new(shape, data).into()
}

fn impl_prim_mon_fast_fn(prim: ImplPrimitive, span: usize) -> Option<ValueMonFn> {
    use ImplPrimitive::*;
    Some(match prim {
        ASin => spanned_mon_fn(span, |v, _, env| Value::asin(v, env)),
        ACos => spanned_mon_fn(span, |v, _, env| Value::acos(v, env)),
        ATan => spanned_mon_fn(span, |v, _, env| Value::atan(v, env)),
        ASinH => spanned_mon_fn(span, |v, _, env| Value::asinh(v, env)),
        ACosH => spanned_mon_fn(span, |v, _, env| Value::acosh(v, env)),
        ATanH => spanned_mon_fn(span, |v, _, env| Value::atanh(v, env)),
        UnFix => spanned_mon_fn(span, |mut v, d, env| {
            v.unfix_depth(d, env)?;
            Ok(v)
        }),
        TransposeN(n) => spanned_mon_fn(span, move |mut v, d, _| {
            Value::transpose_depth(&mut v, d, n);
            Ok(v)
        }),
        DeshapeSub(i) => spanned_mon_fn(span, move |mut v, d, env| {
            Value::deshape_sub(&mut v, i, d, true, env.ctx())?;
            Ok(v)
        }),
        ReplaceRand => spanned_mon_fn(span, |v, d, _| Ok(replace_rand(&v, d))),
        SortDown => spanned_mon_fn(span, |mut v, d, _| {
            v.sort_down_depth(d);
            Ok(v)
        }),
        _ => return None,
    })
}

fn prim_mon2_fast_fn(prim: Primitive, span: usize) -> Option<ValueMon2Fn> {
    use Primitive::*;
    Some(match prim {
        Dup => spanned_mon2_fn(span, |v, _, _| Ok((v.clone(), v))),
        _ => return None,
    })
}

fn impl_prim_mon2_fast_fn(prim: ImplPrimitive, span: usize) -> Option<ValueMon2Fn> {
    use ImplPrimitive::*;
    Some(match prim {
        UnCouple => spanned_mon2_fn(span, |v, d, env| v.uncouple_depth(d, env)),
        UnJoin => spanned_mon2_fn(span, |v, d, env| v.unjoin_depth(d, false, env)),
        UnJoinEnd => spanned_mon2_fn(span, |v, d, env| v.unjoin_depth(d, true, env)),
        _ => return None,
    })
}

pub(crate) fn f_mon_fast_fn(node: &Node, env: &Uiua) -> Option<(ValueMonFn, usize)> {
    if let Node::Prim(Primitive::Identity, span) = node {
        return Some((spanned_mon_fn(*span, |v, _, _| Ok(v)), 0));
    }
    thread_local! {
        static CACHE: RefCell<HashMap<Node, Option<(ValueMonFn, usize)>>>
        = RefCell::new(HashMap::new());
    }
    CACHE.with(|cache| {
        if let Some(f_d) = cache.borrow().get(node).cloned() {
            return f_d;
        }
        let f_d = f_mon_fast_fn_impl(node, false, env);
        cache.borrow_mut().insert(node.clone(), f_d.clone());
        f_d
    })
}

fn f_mon_fast_fn_impl(nodes: &[Node], deep: bool, env: &Uiua) -> Option<(ValueMonFn, usize)> {
    use Primitive::*;
    Some(match nodes {
        [] => (Rc::new(|val, _, _| Ok(val)), 0),
        // Box and UnBox cannot be combined with other depth primitives because
        // they affect shape matching between rows.
        // We handle them separately here.
        &[Node::Prim(Box, span)] if !deep => {
            (spanned_mon_fn(span, |v, d, _| Ok(v.box_depth(d).into())), 0)
        }
        &[Node::ImplPrim(ImplPrimitive::UnBox(_), span)] if !deep => {
            (spanned_mon_fn(span, Value::unboxed_depth), 0)
        }
        &[Node::Prim(prim, span)] => {
            let f = prim_mon_fast_fn(prim, span)?;
            (f, 0)
        }
        &[Node::ImplPrim(prim, span)] => {
            let f = impl_prim_mon_fast_fn(prim, span)?;
            (f, 0)
        }
        [Node::CustomInverse(cust, _)] => {
            return if let Ok(f) = cust.normal.as_ref() {
                f_mon_fast_fn_impl(f.node.as_slice(), deep, env)
            } else {
                None
            };
        }
        [Node::Mod(Rows, args, _)] => {
            let (f, d) = f_mon_fast_fn(&args[0].node, env)?;
            (f, d + 1)
        }
        [Node::Mod(Reduce, args, _)] if args[0].sig == (2, 1) => {
            let args = args.clone();
            let f = Rc::new(move |val, depth, env: &mut Uiua| -> UiuaResult<Value> {
                env.push(val);
                reduce::reduce(args.clone(), depth, env)?;
                let val = env.pop("reduced function result")?;
                Ok(val)
            });
            (f, 0)
        }
        [Node::Prim(Pop, _), Node::Push(repl, _)] => {
            let replacement = repl.clone();
            (
                Rc::new(move |val, depth, env| val.replace_depth(replacement.clone(), depth, env)),
                0,
            )
        }
        [Node::CopyToUnder(1, _)] => (
            Rc::new(move |val, depth, env| {
                for row in val.depth_rows(depth) {
                    env.push_under(row);
                }
                Ok(val)
            }),
            0,
        ),
        [
            Node::ImplPrim(ImplPrimitive::UnBox(_), _),
            Node::Prim(Len, _),
        ] => (
            Rc::new(move |val, depth, env| {
                let depth = depth.min(val.rank());
                let shape: crate::Shape = val.shape.iter().take(depth).copied().collect();
                Ok(match val {
                    Value::Box(arr) if arr.rank() == depth => Array::new(
                        arr.shape,
                        (arr.data.into_iter())
                            .map(|Boxed(val)| val.row_count() as f64)
                            .collect::<EcoVec<_>>(),
                    )
                    .into(),
                    val => {
                        let len = val.shape.get(depth).copied().unwrap_or(1);
                        if len <= u8::MAX as usize {
                            let size = validate_size::<u8>(shape.iter().copied(), env)?;
                            Array::new(shape, eco_vec![len as u8; size]).into()
                        } else {
                            let size = validate_size::<f64>(shape.iter().copied(), env)?;
                            Array::new(shape, eco_vec![len as f64; size]).into()
                        }
                    }
                })
            }),
            0,
        ),
        nodes if !deep => {
            let mut start = 0;
            let mut func: Option<(ValueMonFn, usize)> = None;
            'outer: loop {
                for len in [1, 2] {
                    let end = start + len;
                    if end > nodes.len() {
                        break;
                    }
                    let nodes = &nodes[start..end];
                    let Some((f, d)) = f_mon_fast_fn_impl(nodes, true, env) else {
                        continue;
                    };
                    func = Some(if let Some((func, fd)) = func {
                        (
                            mon_fn(move |val, depth, env| {
                                f(func(val, depth + fd, env)?, depth + d, env)
                            }),
                            0,
                        )
                    } else {
                        (f, d)
                    });
                    start = end;
                    continue 'outer;
                }
                if start == nodes.len() {
                    break;
                } else {
                    return None;
                }
            }
            func?
        }
        _ => return None,
    })
}

fn f_mon2_fast_fn(nodes: &[Node], env: &Uiua) -> Option<(ValueMon2Fn, usize)> {
    f_mon2_fast_fn_impl(nodes, env)
}
fn f_mon2_fast_fn_impl(nodes: &[Node], env: &Uiua) -> Option<(ValueMon2Fn, usize)> {
    use Primitive::*;
    Some(match nodes {
        &[Node::Prim(prim, span)] => {
            let f = prim_mon2_fast_fn(prim, span)?;
            (f, 0)
        }
        &[Node::ImplPrim(prim, span)] => {
            let f = impl_prim_mon2_fast_fn(prim, span)?;
            (f, 0)
        }
        [Node::CustomInverse(cust, _)] => {
            return if let Ok(f) = cust.normal.as_ref() {
                f_mon2_fast_fn_impl(f.node.as_slice(), env)
            } else {
                None
            };
        }
        [Node::Mod(Rows, args, _)] => {
            let (f, d) = f_mon2_fast_fn(args[0].node.as_slice(), env)?;
            (f, d + 1)
        }
        // By monadic
        [Node::Mod(By, args, _)] if args[0].sig == (1, 1) => {
            let get_second = f_mon_fast_fn_impl(args[0].node.as_slice(), false, env)?;
            let f = std::boxed::Box::new(move |val: Value, depth: usize, env: &mut Uiua| {
                Ok((get_second.0(val.clone(), depth, env)?, val))
            });
            (f, 0)
        }
        // On monadic
        [Node::Mod(On, args, _)] if args[0].sig == (1, 1) => {
            let get_second = f_mon_fast_fn_impl(args[0].node.as_slice(), false, env)?;
            let f = std::boxed::Box::new(move |val: Value, depth: usize, env: &mut Uiua| {
                Ok((val.clone(), get_second.0(val, depth, env)?))
            });
            (f, 0)
        }
        // By constant
        [Node::Prim(Identity, _), Node::Push(repl, _)] => {
            let repl = repl.clone();
            let f = std::boxed::Box::new(move |val: Value, depth: usize, env: &mut Uiua| {
                let replaced = val.replace_depth(repl.clone(), depth, env)?;
                Ok((replaced, val))
            });
            (f, 0)
        }
        // On constant
        [Node::Push(repl, _), Node::Prim(Flip, _)] => {
            let repl = repl.clone();
            let f = std::boxed::Box::new(move |val: Value, depth: usize, env: &mut Uiua| {
                let replaced = val.replace_depth(repl.clone(), depth, env)?;
                Ok((val, replaced))
            });
            (f, 0)
        }
        // Push after mon1
        [rest @ .., Node::Push(repl, _)] => {
            let (before, d1) = f_mon_fast_fn_impl(rest, false, env)?;
            let repl = repl.clone();
            let f = std::boxed::Box::new(move |val: Value, depth: usize, env: &mut Uiua| {
                let before = before(val.clone(), d1 + depth, env)?;
                let replaced = val.replace_depth(repl.clone(), depth, env)?;
                Ok((before, replaced))
            });
            (f, 0)
        }
        // Rand after mon1
        [rest @ .., Node::Prim(Rand, _)] => {
            let (before, d1) = f_mon_fast_fn_impl(rest, false, env)?;
            let f = std::boxed::Box::new(move |val: Value, depth: usize, env: &mut Uiua| {
                let replaced = replace_rand(&val, depth);
                let before = before(val, d1 + depth, env)?;
                Ok((before, replaced))
            });
            (f, 0)
        }
        _ => return None,
    })
}

impl Value {
    fn replace_depth(&self, mut replacement: Value, depth: usize, env: &Uiua) -> UiuaResult<Value> {
        let depth = self.rank().min(depth);
        let prefix = &self.shape[..depth];
        val_as_arr!(&mut replacement, |arr| arr
            .repeat_shape(Shape::from(prefix), env))?;
        Ok(replacement)
    }
}

impl<T: ArrayValue> Array<T> {
    fn repeat_shape(&mut self, mut shape_prefix: Shape, env: &Uiua) -> UiuaResult {
        let count = shape_prefix.elements();
        swap(&mut self.shape, &mut shape_prefix);
        self.shape.extend(shape_prefix);
        match count {
            0 => {
                self.data = CowSlice::default();
            }
            1 => {}
            n => {
                let size = validate_size::<T>([n, self.data.len()], env)?;
                let mut new_data = CowSlice::with_capacity(size);
                for _ in 0..n {
                    new_data.extend_from_slice(&self.data);
                }
                self.data = new_data;
            }
        }
        self.validate();
        Ok(())
    }
}

fn spanned_dy_fn(
    span: usize,
    f: impl Fn(Value, Value, &Uiua) -> UiuaResult<Value> + 'static,
) -> ValueDyFn {
    Box::new(move |a, b, _, env| env.without_fill(|env| env.with_span(span, |env| f(a, b, env))))
}

fn prim_dy_fast_fn(
    prim: Primitive,
    span: usize,
    _a_filled: bool,
    b_filled: bool,
) -> Option<ValueDyFn> {
    use Primitive::*;
    use std::boxed::Box;
    Some(match prim {
        Add => spanned_dy_fn(span, Value::add),
        Sub => spanned_dy_fn(span, Value::sub),
        Mul => spanned_dy_fn(span, Value::mul),
        Div => spanned_dy_fn(span, Value::div),
        Pow => spanned_dy_fn(span, Value::pow),
        Modulo => spanned_dy_fn(span, Value::modulo),
        Eq => spanned_dy_fn(span, Value::is_eq),
        Ne => spanned_dy_fn(span, Value::is_ne),
        Lt => spanned_dy_fn(span, Value::other_is_lt),
        Gt => spanned_dy_fn(span, Value::other_is_gt),
        Le => spanned_dy_fn(span, Value::other_is_le),
        Ge => spanned_dy_fn(span, Value::other_is_ge),
        Match => Box::new(move |a, b, depth, env| {
            env.with_span(span, |env| a.match_depth(b, depth, env))
        }),
        Complex => spanned_dy_fn(span, Value::complex),
        Max => spanned_dy_fn(span, Value::max),
        Min => spanned_dy_fn(span, Value::min),
        Atan => spanned_dy_fn(span, Value::atan2),
        Rotate if !b_filled => Box::new(move |a, mut b, depth, env| {
            env.with_span(span, |env| {
                a.rotate_depth(&mut b, depth, true, env)?;
                Ok(b)
            })
        }),
        _ => return None,
    })
}

fn impl_prim_dy_fast_fn(
    prim: ImplPrimitive,
    span: usize,
    _a_filled: bool,
    b_filled: bool,
) -> Option<ValueDyFn> {
    use ImplPrimitive::*;
    use std::boxed::Box;
    Some(match prim {
        Log => spanned_dy_fn(span, Value::log),
        AntiRotate if !b_filled => Box::new(move |a, mut b, depth, env| {
            env.with_span(span, |env| {
                a.rotate_depth(&mut b, depth, false, env)?;
                Ok(b)
            })
        }),
        _ => return None,
    })
}

pub(crate) fn f_dy_fast_fn(
    nodes: &[Node],
    a_filled: bool,
    b_filled: bool,
) -> Option<(ValueDyFn, usize)> {
    use Primitive::*;
    use std::boxed::Box;

    match nodes {
        &[Node::Prim(prim, span)] => Some((prim_dy_fast_fn(prim, span, a_filled, b_filled)?, 0)),
        &[Node::ImplPrim(prim, span)] => {
            Some((impl_prim_dy_fast_fn(prim, span, a_filled, b_filled)?, 0))
        }
        [Node::Mod(Rows, args, _)] => {
            f_dy_fast_fn(args[0].node.as_slice(), a_filled, b_filled).map(|(f, d)| (f, d + 1))
        }
        [Node::Prim(Flip, _), rest @ ..] => {
            let (f, depth) = f_dy_fast_fn(rest, a_filled, b_filled)?;
            let f = Box::new(move |a, b, depth, env: &mut Uiua| f(b, a, depth, env));
            Some((f, depth))
        }
        _ => None,
    }
}

pub fn each(ops: Ops, env: &mut Uiua) -> UiuaResult {
    crate::profile_function!();
    let [f] = get_ops(ops, env)?;
    let sig = f.sig;
    match sig.args() {
        0 => env.without_fill(|env| env.exec(&f)),
        1 => each1(f, env.pop(1)?, env),
        2 => each2(f, env.pop(1)?, env.pop(2)?, env),
        n => {
            let mut args = Vec::with_capacity(n);
            for i in 0..n {
                args.push(env.pop(i + 1)?);
            }
            eachn(f, args, env)
        }
    }
}

pub(crate) fn each1(f: SigNode, mut xs: Value, env: &mut Uiua) -> UiuaResult {
    if let Some((f, ..)) = f_mon_fast_fn(&f.node, env) {
        let rank = xs.rank();
        let val = f(xs, rank, env)?;
        env.push(val);
        return Ok(());
    } else if let Some((f, ..)) = f_mon2_fast_fn(&f.node, env) {
        let rank = xs.rank();
        let (xs, ys) = f(xs, rank, env)?;
        env.push(ys);
        env.push(xs);
        return Ok(());
    }
    let outputs = f.sig.outputs();
    let mut new_values = value_accs(outputs, xs.shape.elements());
    let new_shape = xs.shape.clone();
    let is_empty = outputs > 0 && xs.row_count() == 0;
    let per_meta = xs.meta.take_per_meta();
    env.without_fill(|env| -> UiuaResult {
        for val in xs.into_elements() {
            env.push(val);
            env.exec(&f)?;
            for i in 0..outputs {
                new_values[i].push(env.pop("each's function result")?, env)?;
            }
        }
        Ok(())
    })?;
    for new_values in new_values.into_iter().rev() {
        let mut new_shape = new_shape.clone();
        let mut eached = new_values.finish();
        if is_empty {
            eached.pop_row();
        }
        new_shape.extend_from_slice(eached.shape.row_slice());
        eached.shape = new_shape;
        eached.validate();
        eached.meta.set_per_meta(per_meta.clone());
        env.push(eached);
    }
    Ok(())
}

fn each2(f: SigNode, mut xs: Value, mut ys: Value, env: &mut Uiua) -> UiuaResult {
    if let Some((f, ..)) = f_dy_fast_fn(
        f.node.as_slice(),
        env.ctx().value_for(&xs).is_some(),
        env.ctx().value_for(&ys).is_some(),
    ) {
        let xrank = xs.rank();
        let yrank = ys.rank();
        let val = f(xs, ys, xrank.min(yrank), env)?;
        env.push(val);
    } else {
        let outputs = f.sig.outputs();
        let per_meta = xs.meta.take_per_meta().xor(ys.meta.take_per_meta());
        let xs_fill = xs.fill(env);
        let ys_fill = ys.fill(env);
        let new_values = env.without_fill(|env| {
            bin_pervade_values(xs, ys, xs_fill, ys_fill, outputs, env, |x, y, env| {
                env.push(y);
                env.push(x);
                env.exec(&f)?;
                (0..outputs)
                    .map(|_| env.pop("each's function result"))
                    .collect::<Result<MultiOutput<_>, _>>()
            })
        })?;
        for mut eached in new_values.into_iter().rev() {
            eached.meta.set_per_meta(per_meta.clone());
            env.push(eached);
        }
    }
    Ok(())
}

fn eachn(f: SigNode, mut args: Vec<Value>, env: &mut Uiua) -> UiuaResult {
    for a in 0..args.len() - 1 {
        let (a, b) = args.split_at_mut(a + 1);
        let a = a.last_mut().unwrap();
        for b in b {
            fill_value_shapes(a, b, true, env.ctx())?;
        }
    }
    let outputs = f.sig.outputs();
    let is_empty = args.iter().any(|v| v.shape.elements() == 0);
    let elem_count = args.iter().map(|v| v.shape.elements()).max().unwrap() + is_empty as usize;
    let mut new_values = value_accs(outputs, elem_count);
    let new_shape = args
        .iter()
        .map(|v| &v.shape)
        .max_by_key(|s| s.len())
        .unwrap()
        .clone();
    let per_meta = PersistentMeta::xor_all(args.iter_mut().map(|v| v.meta.take_per_meta()));
    env.without_fill(|env| -> UiuaResult {
        let mut arg_elems: Vec<_> = args
            .into_iter()
            .map(|val| {
                let repetitions = elem_count / val.shape.elements().max(1);
                val.into_elements()
                    .flat_map(move |elem| repeat_n(elem, repetitions))
            })
            .collect();
        for _ in 0..elem_count {
            for arg in arg_elems.iter_mut().rev() {
                env.push(arg.next().unwrap());
            }
            env.exec(&f)?;
            for i in 0..outputs {
                new_values[i].push(env.pop("each's function result")?, env)?;
            }
        }
        Ok(())
    })?;
    for new_values in new_values.into_iter().rev() {
        let mut new_shape = new_shape.clone();
        let mut eached = new_values.finish();
        if is_empty {
            eached.pop_row();
        }
        new_shape.extend_from_slice(&eached.shape.row());
        eached.shape = new_shape;
        eached.meta.set_per_meta(per_meta.clone());
        env.push(eached);
    }
    Ok(())
}

pub fn rows(f: SigNode, depth: usize, inv: bool, env: &mut Uiua) -> UiuaResult {
    crate::profile_function!();
    match f.sig.args() {
        0 => env.without_fill(|env| env.exec(&f)),
        1 => rows1(f, env.pop(1)?, depth, inv, env),
        2 => rows2(f, env.pop(1)?, env.pop(2)?, depth, inv, env),
        n => {
            let mut args = Vec::with_capacity(n);
            for i in 0..n {
                args.push(env.pop(i + 1)?);
            }
            rowsn(f, args, depth, inv, env)
        }
    }
}

fn collect_outputs(
    outputs: MultiOutput<ValueAcc>,
    is_scalar: bool,
    is_empty: bool,
    per_meta: PersistentMeta,
    env: &mut Uiua,
) -> UiuaResult {
    for new_rows in outputs.into_iter().rev() {
        let mut val = new_rows.finish();
        if is_scalar {
            val.undo_fix();
        } else if is_empty {
            val.pop_row();
        }
        val.meta.set_per_meta(per_meta.clone());
        env.push(val);
    }
    Ok(())
}

pub fn rows1(f: SigNode, mut xs: Value, depth: usize, inv: bool, env: &mut Uiua) -> UiuaResult {
    if !inv && !env.fill_exists() {
        if let Some((f, mut d)) = f_mon_fast_fn(&f.node, env) {
            d += depth;
            let val = env.without_fill(|env| f(xs, d + 1, env))?;
            env.push(val);
            return Ok(());
        } else if let Some((f, mut d)) = f_mon2_fast_fn(&f.node, env) {
            d += depth;
            let (xs, ys) = env.without_fill(|env| f(xs, d + 1, env))?;
            env.push(ys);
            env.push(xs);
            return Ok(());
        }
    }
    let outputs = f.sig.outputs();
    let is_scalar = xs.rank() == 0;
    let is_empty = outputs > 0 && xs.row_count() == 0;
    let mut new_rows = value_accs(outputs, xs.row_count() + is_empty as usize);
    let mut per_meta = xs.meta.take_per_meta();
    if depth == 0 {
        env.without_fill(|env| -> UiuaResult {
            if is_empty && depth == 0 && push_empty_rows_value(&f, [&xs], inv, &mut per_meta, env) {
                new_rows.clear();
            } else {
                for row in xs.into_rows() {
                    env.push(row.unboxed_if(inv));
                    env.exec(&f)?;
                    for i in 0..outputs {
                        new_rows[i].push(env.pop("rows' function result")?.boxed_if(inv), env)?;
                    }
                }
            }
            Ok(())
        })?
    } else {
        for row in xs.into_rows() {
            rows1(f.clone(), row, depth - 1, inv, env)?;
            for i in 0..outputs {
                new_rows[i].push(env.pop("rows' function result")?, env)?;
            }
        }
    };
    collect_outputs(new_rows, is_scalar, is_empty, per_meta, env)
}

fn rows2(
    f: SigNode,
    mut xs: Value,
    mut ys: Value,
    depth: usize,
    inv: bool,
    env: &mut Uiua,
) -> UiuaResult {
    let outputs = f.sig.outputs();
    let both_scalar = xs.rank() == 0 && ys.rank() == 0;
    if both_scalar {
        // Simple path if both are scalars
        env.push(ys.unboxed_if(inv));
        env.push(xs.unboxed_if(inv));
        env.exec(&f)?;
        if inv {
            for val in env.n_mut(outputs)? {
                *val = Boxed(take(val)).into();
            }
        }
        return Ok(());
    }
    if !inv
        && let Some((f, f_depth)) = f_dy_fast_fn(
            f.node.as_slice(),
            env.ctx().value_for(&xs).is_some(),
            env.ctx().value_for(&ys).is_some(),
        )
    {
        let val = f(xs, ys, f_depth + depth + 1, env)?;
        env.push(val);
        return Ok(());
    }
    match (xs.row_count(), ys.row_count()) {
        (_, 1) => {
            ys.undo_fix();
            ys = ys.unboxed_if(inv);
            let is_empty = outputs > 0 && xs.row_count() == 0;
            let mut new_rows = value_accs(outputs, xs.row_count());
            let mut per_meta = xs.meta.take_per_meta();
            if depth == 0 {
                env.without_fill(|env| -> UiuaResult {
                    if (is_empty && depth == 0)
                        && ({
                            ys.fix();
                            push_empty_rows_value(&f, [&xs, &ys], inv, &mut per_meta, env)
                        } || {
                            ys.undo_fix();
                            false
                        })
                    {
                        new_rows.clear();
                    } else {
                        for x in xs.into_rows() {
                            env.push(ys.clone());
                            env.push(x.unboxed_if(inv));
                            env.exec(&f)?;
                            for i in 0..outputs {
                                new_rows[i]
                                    .push(env.pop("rows's function result")?.boxed_if(inv), env)?;
                            }
                        }
                    }
                    Ok(())
                })?
            } else {
                for x in xs.into_rows() {
                    rows2(f.clone(), x, ys.clone(), depth - 1, inv, env)?;
                    for i in 0..outputs {
                        new_rows[i].push(env.pop("rows's function result")?, env)?;
                    }
                }
            };
            collect_outputs(new_rows, false, is_empty, per_meta, env)
        }
        (1, _) => {
            xs.undo_fix();
            xs = xs.unboxed_if(inv);
            let is_empty = outputs > 0 && ys.row_count() == 0;
            let mut new_rows = value_accs(outputs, ys.row_count());
            let mut per_meta = ys.meta.take_per_meta();
            if depth == 0 {
                env.without_fill(|env| -> UiuaResult {
                    if (is_empty && depth == 0)
                        && ({
                            xs.fix();
                            push_empty_rows_value(&f, [&xs, &ys], inv, &mut per_meta, env)
                        } || {
                            xs.undo_fix();
                            false
                        })
                    {
                        new_rows.clear();
                    } else {
                        for y in ys.into_rows() {
                            env.push(y.unboxed_if(inv));
                            env.push(xs.clone());
                            env.exec(&f)?;
                            for i in 0..outputs {
                                new_rows[i]
                                    .push(env.pop("rows's function result")?.boxed_if(inv), env)?;
                            }
                        }
                    }
                    Ok(())
                })?
            } else {
                for y in ys.into_rows() {
                    rows2(f.clone(), xs.clone(), y, depth - 1, inv, env)?;
                    for i in 0..outputs {
                        new_rows[i].push(env.pop("rows's function result")?, env)?;
                    }
                }
            };
            collect_outputs(new_rows, false, is_empty, per_meta, env)
        }
        (a, b) => {
            if a != b {
                return Err(env.error(format!(
                    "Cannot {} arrays with different number of rows {a} and {b}",
                    if inv {
                        Primitive::Inventory
                    } else {
                        Primitive::Rows
                    }
                    .format(),
                )));
            }
            let is_empty = outputs > 0 && (xs.row_count() == 0 || ys.row_count() == 0);
            let mut new_rows = value_accs(outputs, xs.row_count() + is_empty as usize);
            let mut per_meta = xs.meta.take_per_meta().xor(ys.meta.take_per_meta());
            if depth == 0 {
                env.without_fill(|env| -> UiuaResult {
                    if is_empty && push_empty_rows_value(&f, [&xs, &ys], inv, &mut per_meta, env) {
                        new_rows.clear();
                    } else {
                        for (x, y) in xs.into_rows().zip(ys.into_rows()) {
                            env.push(y.unboxed_if(inv));
                            env.push(x.unboxed_if(inv));
                            env.exec(&f)?;
                            for i in 0..outputs {
                                new_rows[i]
                                    .push(env.pop("rows's function result")?.boxed_if(inv), env)?;
                            }
                        }
                    }
                    Ok(())
                })?
            } else {
                for (x, y) in xs.into_rows().zip(ys.into_rows()) {
                    rows2(f.clone(), x, y, depth - 1, inv, env)?;
                    for i in 0..outputs {
                        new_rows[i].push(env.pop("rows's function result")?, env)?;
                    }
                }
            };
            collect_outputs(new_rows, false, is_empty, per_meta, env)
        }
    }
}

fn rowsn(f: SigNode, args: Vec<Value>, depth: usize, inv: bool, env: &mut Uiua) -> UiuaResult {
    let outputs = f.sig.outputs();
    let prim = if inv {
        Primitive::Inventory
    } else {
        Primitive::Rows
    };
    if args.iter().any(|v| v.row_count() == 0)
        && push_empty_rows_value(&f, &args, inv, &mut Default::default(), env)
    {
        return Ok(());
    }
    let FixedRowsData {
        mut rows,
        row_count,
        is_empty,
        all_scalar,
        per_meta,
        ..
    } = fixed_rows(prim.format(), outputs, args, env)?;
    let mut new_values = value_accs(outputs, row_count);
    if depth == 0 {
        env.without_fill(|env| -> UiuaResult {
            for _ in 0..row_count {
                for arg in rows.iter_mut().rev() {
                    match arg {
                        Ok(rows) => env.push(rows.next().unwrap().unboxed_if(inv)),
                        Err(row) => env.push(row.clone().unboxed_if(inv)),
                    }
                }
                env.exec(&f)?;
                for i in 0..outputs {
                    new_values[i].push(env.pop("rows's function result")?.boxed_if(inv), env)?;
                }
            }
            Ok(())
        })?
    } else {
        for _ in 0..row_count {
            let args: Vec<_> = rows
                .iter_mut()
                .map(|arg| match arg {
                    Ok(rows) => rows.next().unwrap(),
                    Err(row) => row.clone(),
                })
                .collect();
            rowsn(f.clone(), args, depth - 1, inv, env)?;
            for i in 0..outputs {
                new_values[i].push(env.pop("rows's function result")?, env)?;
            }
        }
    };
    for new_values in new_values.into_iter().rev() {
        let mut rowsed = new_values.finish();
        if all_scalar {
            rowsed.undo_fix();
        } else if is_empty {
            rowsed.pop_row();
        }
        rowsed.validate();
        rowsed.meta.set_per_meta(per_meta.clone());
        env.push(rowsed);
    }
    Ok(())
}

pub fn reduce_conjoin_inventory(ops: Ops, env: &mut Uiua) -> UiuaResult {
    let [f] = get_ops(ops, env)?;
    if f.sig.outputs() != 1 {
        return Err(env.error(
            "/◇⊂⍚'s function does not return a single value. \
            This is a bug in the interpreter.",
        ));
    }
    let mut args = Vec::with_capacity(f.sig.args());
    for i in 0..f.sig.args() {
        args.push(env.pop(i + 1)?);
    }
    if args.iter().any(|v| v.row_count() == 0)
        && args.iter().all(|v| v.row_count() <= 1)
        && push_empty_rows_value(&f, &args, false, &mut Default::default(), env)
    {
        return Ok(());
    }
    let FixedRowsData {
        mut rows,
        row_count,
        all_scalar,
        ..
    } = fixed_rows(Primitive::Inventory.format(), 1, args, env)?;
    let mut acc = if let Some(fv) = env.value_fill() {
        fv.value.clone()
    } else if row_count == 0 {
        env.push(Array::<f64>::default());
        return Ok(());
    } else if all_scalar {
        for rows in rows.into_iter().rev() {
            env.push(match rows {
                Ok(mut rows) => rows.next().unwrap_or_default(),
                Err(row) => row.unboxed(),
            });
        }
        env.exec(&f)?;
        let val = env.pop("accumulator")?;
        env.push(Boxed(val));
        return Ok(());
    } else {
        for arg in rows.iter_mut().rev() {
            match arg {
                Ok(rows) => env.push(rows.next().unwrap().unboxed()),
                Err(row) => env.push(row.clone().unboxed()),
            }
        }
        env.without_fill(|env| -> UiuaResult<Value> {
            env.exec(&f)?;
            env.pop("accumulator")
        })?
    };
    env.without_fill(|env| -> UiuaResult {
        for _ in 1..row_count {
            for arg in rows.iter_mut().rev() {
                match arg {
                    Ok(rows) => env.push(rows.next().unwrap().unboxed()),
                    Err(row) => env.push(row.clone().unboxed()),
                }
            }
            env.exec(&f)?;
            let item = env.pop("accumulator")?;
            acc = acc.join(item, true, env)?;
        }
        if row_count == 1 && acc.rank() == 0 {
            acc.fix();
        }
        env.push(acc);
        Ok(())
    })
}
