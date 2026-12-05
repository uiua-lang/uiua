//! Best effort type checking for ≡ on empty arrays

use std::{array, cmp::Ordering, mem::take};

use uiua_parser::PrimClass;

use crate::{
    Array, Assembly, Boxed, Complex, ImplPrimitive, Node, PersistentMeta, Primitive, Shape,
    SigNode, SysOp, Uiua, Value, cowslice::CowSlice,
};

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
enum ScalarType {
    Real,
    Complex,
    Char,
    Box(Option<Box<Ty>>),
    #[cfg(feature = "ga")]
    Multivector,
}

impl Value {
    fn scalar_ty(&self) -> ScalarType {
        match self {
            Value::Num(_) => ScalarType::Real,
            Value::Byte(_) => ScalarType::Real,
            Value::Complex(_) => ScalarType::Complex,
            Value::Char(_) => ScalarType::Char,
            Value::Box(arr) => ScalarType::Box(if arr.data.is_empty() {
                None
            } else if (arr.data.windows(2)).all(|w| w[0].0.row_ty() == w[1].0.row_ty()) {
                Some(Box::new(arr.data[0].0.ty()))
            } else {
                None
            }),
            #[cfg(feature = "ga")]
            Value::Mv(_) => ScalarType::Multivector,
        }
    }
    fn ty(&self) -> Ty {
        Ty {
            scalar: self.scalar_ty(),
            shape: self.shape.clone(),
            int: match self {
                Value::Num(n) if self.shape.elements() == 1 && n.data[0].fract() == 0.0 => {
                    Some(n.data[0] as isize)
                }
                Value::Byte(n) if self.shape.elements() == 1 => Some(n.data[0] as isize),
                _ => None,
            },
        }
    }
    fn row_ty(&self) -> Ty {
        Ty {
            scalar: self.scalar_ty(),
            shape: self.shape.row(),
            int: match self {
                Value::Num(n) if self.shape.elements() == 1 && n.data[0].fract() == 0.0 => {
                    Some(n.data[0] as isize)
                }
                Value::Byte(n) if self.shape.elements() == 1 => Some(n.data[0] as isize),
                _ => None,
            },
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
struct Ty {
    scalar: ScalarType,
    shape: Shape,
    int: Option<isize>,
}

impl Ty {
    fn new(scalar: ScalarType, shape: impl Into<Shape>) -> Self {
        Self {
            scalar,
            shape: shape.into(),
            int: None,
        }
    }
    fn unboxed(self) -> Ty {
        if let ScalarType::Box(ty) = self.scalar {
            if let Some(ty) = ty {
                *ty
            } else {
                Ty::new(ScalarType::Real, [0])
            }
        } else {
            self
        }
    }
}

#[derive(Debug)]
enum TypeError {
    StackUnderflow,
    NotSupported,
    Other,
}

fn make_val(mut ty: Ty) -> Value {
    ty.shape.prepend(0);
    match ty.scalar {
        ScalarType::Real => Array::<u8>::new(ty.shape, CowSlice::default()).into(),
        ScalarType::Complex => Array::<Complex>::new(ty.shape, CowSlice::default()).into(),
        ScalarType::Char => Array::<char>::new(ty.shape, CowSlice::default()).into(),
        ScalarType::Box(_) => Array::<Boxed>::new(ty.shape, CowSlice::default()).into(),
        #[cfg(feature = "ga")]
        ScalarType::Multivector => {
            Array::<crate::Multivector>::new(ty.shape, CowSlice::default()).into()
        }
    }
}

pub(crate) fn push_empty_rows_value<'a, I>(
    f: &SigNode,
    args: I,
    inventory: bool,
    per_meta: &mut PersistentMeta,
    env: &mut Uiua,
) -> bool
where
    I: IntoIterator<Item = &'a Value>,
    I::IntoIter: DoubleEndedIterator,
{
    // dbg!(f);
    if inventory {
        let per_meta = take(per_meta);
        for _ in 0..f.sig.outputs().saturating_sub(1) {
            let mut arr = Array::<Boxed>::new([0], CowSlice::default());
            arr.meta.set_per_meta(per_meta.clone());
            env.push(arr);
        }
        if f.sig.outputs() > 0 {
            let mut arr = Array::<Boxed>::new([0], CowSlice::default());
            arr.meta.set_per_meta(per_meta);
            env.push(arr);
        }
        return true;
    }
    let mut stack = Vec::new();
    for arg in args.into_iter().rev() {
        stack.push(arg.row_ty())
    }
    let mut rt = TypeRt {
        stack,
        under_stack: (env.rt.under_stack.iter())
            .rev()
            .take(f.sig.under_args())
            .rev()
            .map(Value::row_ty)
            .collect(),
        asm: &env.asm,
    };
    match rt.node(&f.node) {
        Ok(()) => {
            let per_meta = take(per_meta);
            let count = rt.stack.len();
            let mut tys = rt.stack.into_iter();
            for ty in tys.by_ref().take(count.saturating_sub(1)) {
                let mut val = make_val(ty);
                val.meta.set_per_meta(per_meta.clone());
                env.push(val);
            }
            if let Some(ty) = tys.next() {
                let mut val = make_val(ty);
                val.meta.set_per_meta(per_meta);
                env.push(val);
            }
            true
        }
        Err(_) => false,
    }
}

struct TypeRt<'a> {
    stack: Vec<Ty>,
    under_stack: Vec<Ty>,
    asm: &'a Assembly,
}

impl TypeRt<'_> {
    #[allow(clippy::collapsible_match)]
    fn node(&mut self, node: &Node) -> Result<(), TypeError> {
        use Primitive::*;
        match node {
            Node::Run(nodes) => nodes.iter().try_for_each(|node| self.node(node))?,
            Node::Push(val, _) => self.stack.push(val.row_ty()),
            Node::Call(f, _) => self.node(&self.asm[f])?,
            Node::Prim(prim, _) if prim.outputs() == Some(0) && prim.args().is_some() => {
                for _ in 0..prim.args().unwrap() {
                    self.pop()?;
                }
            }
            Node::Prim(prim, _) => match prim {
                Dup => {
                    let val = self.pop()?;
                    self.stack.push(val.clone());
                    self.stack.push(val);
                }
                Flip => {
                    let a = self.pop()?;
                    let b = self.pop()?;
                    self.stack.push(a);
                    self.stack.push(b);
                }
                Not | Sign | Neg | Abs | Sqrt | Floor | Ceil | Round => {
                    let x = self.pop()?;
                    self.stack.push(x);
                }
                Add | Sub | Mul | Div | Pow | Modulo => {
                    let a = self.pop()?;
                    let b = self.pop()?;
                    let shape = if a.shape.len() > b.shape.len() {
                        a.shape
                    } else {
                        b.shape
                    };
                    let scalar = match (prim, a.scalar, b.scalar) {
                        (Sub, ScalarType::Char, ScalarType::Char) => ScalarType::Real,
                        (_, a, b) => a.max(b),
                    };
                    self.stack.push(Ty::new(scalar, shape));
                }
                Couple => {
                    let a = self.pop()?;
                    let b = self.pop()?;
                    let scalar = a.scalar.max(b.scalar);
                    let mut shape = if a.shape.len() > b.shape.len() {
                        a.shape
                    } else {
                        b.shape
                    };
                    shape.prepend(2);
                    self.stack.push(Ty::new(scalar, shape));
                }
                Join => {
                    let mut a = self.pop()?;
                    let mut b = self.pop()?;
                    let scalar = a.scalar.max(b.scalar);
                    let shape = match a.shape.len().cmp(&b.shape.len()) {
                        Ordering::Equal => {
                            *a.shape.row_count_mut() += b.shape.row_count();
                            a.shape
                        }
                        Ordering::Less => {
                            *b.shape.row_count_mut() += 1;
                            b.shape
                        }
                        Ordering::Greater => {
                            *a.shape.row_count_mut() += 1;
                            a.shape
                        }
                    };
                    self.stack.push(Ty::new(scalar, shape));
                }
                Match | Has => {
                    self.pop()?;
                    self.pop()?;
                    self.stack.push(Ty::new(ScalarType::Real, []));
                }
                Get => {
                    let _key = self.pop()?;
                    let val = self.pop()?;
                    self.stack.push(val);
                }
                Parse => {
                    let x = self.pop()?;
                    let mut shape = x.shape;
                    if !matches!(x.scalar, ScalarType::Box(_)) {
                        shape.pop();
                    }
                    self.stack.push(Ty::new(ScalarType::Real, shape));
                }
                Box => {
                    let x = self.pop()?;
                    let boxed = Ty::new(ScalarType::Box(Some(x.into())), []);
                    self.stack.push(boxed);
                }
                First | Last => {
                    let mut x = self.pop()?;
                    x.shape.make_row();
                    self.stack.push(x);
                }
                Identity => {}
                Keep => {
                    let counts = self.pop()?;
                    let mut arr = self.pop()?;
                    if let Some(n) = counts.int {
                        *arr.shape.row_count_mut() *= n.unsigned_abs();
                    }
                    self.stack.push(arr);
                }
                Select => {
                    let index = self.pop()?;
                    let from = self.pop()?;
                    let mut shape = index.shape.clone();
                    shape.extend(from.shape.iter().copied().skip(1));
                    self.stack.push(Ty::new(from.scalar, shape));
                }
                Pick => {
                    let index = self.pop()?;
                    let mut from = self.pop()?;
                    if let Some((last, outer)) = index.shape.split_last() {
                        let shape = crate::Shape::from_iter(
                            (outer.iter().copied()).chain(from.shape.iter().copied().skip(*last)),
                        );
                        self.stack.push(Ty::new(from.scalar, shape));
                    } else {
                        if !from.shape.is_empty() {
                            from.shape.remove(0);
                        }
                        self.stack.push(from);
                    }
                }
                Take => {
                    let n = self.pop()?;
                    let mut x = self.pop()?;
                    if let Some(n) = n.int {
                        *x.shape.row_count_mut() = n.unsigned_abs();
                        self.stack.push(x);
                    } else {
                        return Err(TypeError::NotSupported);
                    }
                }
                Drop => {
                    let n = self.pop()?;
                    let mut x = self.pop()?;
                    if let Some(n) = n.int {
                        let len = x.shape.row_count_mut();
                        *len = len.saturating_sub(n.unsigned_abs());
                        self.stack.push(x);
                    } else {
                        return Err(TypeError::NotSupported);
                    }
                }
                Args => {}
                Sys(SysOp::FReadAllStr) => {
                    self.pop()?;
                    self.stack.push(Ty::new(ScalarType::Char, 0));
                }
                Sys(SysOp::FReadAllBytes) => {
                    self.pop()?;
                    self.stack.push(Ty::new(ScalarType::Real, 0));
                }
                prim if prim.outputs() == Some(0) => {
                    if let Some(args) = prim.args() {
                        for _ in 0..args {
                            self.pop()?;
                        }
                    }
                }
                _ => return Err(TypeError::NotSupported),
            },
            Node::ImplPrim(prim, _) => match prim {
                ImplPrimitive::UnBox(_) => {
                    let x = self.pop()?;
                    self.stack.push(x.unboxed());
                }
                ImplPrimitive::UnCouple => {
                    let mut x = self.pop()?;
                    x.shape.make_row();
                    self.stack.push(x.clone());
                    self.stack.push(x);
                }
                ImplPrimitive::UndoFirst | ImplPrimitive::UndoLast => {
                    let a = self.pop()?;
                    self.pop()?;
                    self.stack.push(a);
                }
                ImplPrimitive::UndoKeep => {
                    let _from = self.pop()?;
                    let _counts = self.pop()?;
                    let into = self.pop()?;
                    self.stack.push(into);
                }
                ImplPrimitive::Over => {
                    let a = self.pop()?;
                    let b = self.pop()?;
                    self.stack.push(b.clone());
                    self.stack.push(a);
                    self.stack.push(b);
                }
                ImplPrimitive::Log => {
                    let a = self.pop()?;
                    let b = self.pop()?;
                    let shape = if a.shape.len() > b.shape.len() {
                        a.shape
                    } else {
                        b.shape
                    };
                    let scalar = a.scalar.max(b.scalar);
                    self.stack.push(Ty::new(scalar, shape));
                }
                ImplPrimitive::MvImpl(_) => {
                    let mut a = self.pop()?;
                    a.shape.pop();
                    #[cfg(feature = "ga")]
                    {
                        a.scalar = ScalarType::Multivector;
                    }
                    #[cfg(not(feature = "ga"))]
                    {
                        a.scalar = ScalarType::Complex;
                    }
                    self.stack.push(Ty::new(a.scalar, a.shape));
                }
                ImplPrimitive::UnMv(mode) => {
                    let mut a = self.pop()?;
                    a.shape.push(mode.dims.unwrap_or(2) as usize);
                    a.scalar = ScalarType::Real;
                    self.stack.push(Ty::new(a.scalar, a.shape));
                }
                ImplPrimitive::StackN { .. } => {}
                _ => return Err(TypeError::NotSupported),
            },
            Node::Mod(prim, args, _) => match prim {
                Dip => {
                    let [f] = get_args(args)?;
                    let x = self.pop()?;
                    self.node(&f.node)?;
                    self.stack.push(x);
                }
                Pool | Spawn => {
                    let [f] = get_args(args)?;
                    return self.node(&f.node);
                }
                Reduce => {
                    let [f] = get_args(args)?;
                    match f.node.as_flipped_primitive() {
                        Some((Join, _)) => {
                            let mut x = self.pop()?;
                            if x.shape.len() >= 2 {
                                let b = x.shape.remove(1);
                                let a = x.shape.remove(0);
                                x.shape.insert(0, a * b)
                            }
                            self.stack.push(x);
                        }
                        Some((prim, _)) if prim.class() == PrimClass::DyadicPervasive => {
                            let mut x = self.pop()?;
                            x.shape.make_row();
                            self.stack.push(x);
                        }
                        _ => return Err(TypeError::NotSupported),
                    }
                }
                _ => return Err(TypeError::NotSupported),
            },
            Node::ImplMod(prim, args, _) => match prim {
                &ImplPrimitive::DipN(n) => {
                    let [f] = get_args(args)?;
                    let dipped = self.stack.split_off(n);
                    self.node(&f.node)?;
                    self.stack.extend(dipped);
                }
                _ => return Err(TypeError::NotSupported),
            },
            Node::NoInline(inner) => self.node(inner)?,
            Node::TrackCaller(inner) => self.node(&inner.node)?,
            &Node::PushUnder(n, _) => {
                for _ in 0..n {
                    let value = self.pop()?;
                    self.under_stack.push(value);
                }
            }
            &Node::CopyToUnder(n, _) => {
                for _ in 0..n {
                    let value = self.pop()?;
                    self.under_stack.push(value);
                }
                for ty in self.under_stack.iter().rev().take(n) {
                    self.stack.push(ty.clone());
                }
            }
            &Node::PopUnder(n, _) => {
                for _ in 0..n {
                    let value = self.pop_under()?;
                    self.stack.push(value);
                }
            }
            &Node::Unpack { count, unbox, .. } => {
                let mut x = self.pop()?;
                x.shape.make_row();
                if unbox {
                    x = x.unboxed();
                }
                for _ in 0..count {
                    self.stack.push(x.clone());
                }
            }
            Node::CustomInverse(cust, _) => {
                if let Ok(normal) = &cust.normal {
                    self.node(&normal.node)?;
                } else {
                    return Err(TypeError::NotSupported);
                }
            }
            _ => return Err(TypeError::NotSupported),
        }
        Ok(())
    }
    fn pop(&mut self) -> Result<Ty, TypeError> {
        self.stack.pop().ok_or(TypeError::StackUnderflow)
    }
    fn pop_under(&mut self) -> Result<Ty, TypeError> {
        self.under_stack.pop().ok_or(TypeError::StackUnderflow)
    }
}

fn get_args<const N: usize>(args: &[SigNode]) -> Result<[&SigNode; N], TypeError> {
    if args.len() != N {
        return Err(TypeError::Other);
    }
    Ok(array::from_fn(|i| &args[i]))
}
