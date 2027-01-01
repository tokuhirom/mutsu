//! The frameless form of a small integer body: `{ $^x +& $^y +| +^$x +& $^z }`
//! or `sub rotl(uint32 $n, $b) { $n +< $b +| $n +> (32 - $b) }`.
//!
//! Such a body reads nothing but its parameters and integer constants and
//! only computes, so for plain `Int` arguments its value needs no call frame.
//! [`IntLeaf::run`] works on machine integers; whatever does not fit one (an
//! overflow, a zero divisor, a negative shift count) ends the run with no
//! answer, and the caller makes the ordinary call, which has seen no effect.
//!
//! The form is kept in the chunk's JIT state and compiled once per chunk
//! (`vm/vm_int_leaf.rs`).

/// The most ops an integer leaf may have.
pub const MAX_INT_LEAF_OPS: usize = 32;
/// The deepest its stack may grow.
pub const MAX_INT_LEAF_DEPTH: usize = 8;
/// The most parameters it may have.
pub const MAX_INT_LEAF_PARAMS: usize = 4;

/// One op of an integer leaf: a stack machine over the arguments.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum IntLeafOp {
    /// Push argument `n`.
    Param(u8),
    /// Push a constant.
    Const(i64),
    /// Pop one operand, push the result.
    Negate,
    BitNeg,
    /// Pop two operands, push the result.
    Add,
    Sub,
    Mul,
    Div,
    Mod,
    Pow,
    BitAnd,
    BitOr,
    BitXor,
    ShiftLeft,
    ShiftRight,
}

impl IntLeafOp {
    /// How many operands the op pops.
    // Cost: O(1).
    pub fn pops(self) -> usize {
        match self {
            Self::Param(_) | Self::Const(_) => 0,
            Self::Negate | Self::BitNeg => 1,
            _ => 2,
        }
    }
}

/// A body's integer leaf form.
#[derive(Debug)]
pub struct IntLeaf {
    ops: Box<[IntLeafOp]>,
    /// The inclusive range of each parameter's type.
    ranges: Box<[(i64, i64)]>,
}

impl IntLeaf {
    /// The leaf that runs `ops` on one argument per entry of `ranges`. `None`
    /// when they are no expression that computes something: a bare parameter
    /// answers its container, not a number.
    // Cost: O(n), n = ops.
    pub fn new(ops: Vec<IntLeafOp>, ranges: Vec<(i64, i64)>) -> Option<Self> {
        if ops.len() > MAX_INT_LEAF_OPS || ranges.len() > MAX_INT_LEAF_PARAMS {
            return None;
        }
        let mut depth = 0usize;
        for op in &ops {
            if matches!(op, IntLeafOp::Param(n) if usize::from(*n) >= ranges.len()) {
                return None;
            }
            depth = depth.checked_sub(op.pops())? + 1;
            if depth > MAX_INT_LEAF_DEPTH {
                return None;
            }
        }
        (depth == 1 && ops.last()?.pops() > 0).then(|| Self {
            ops: ops.into_boxed_slice(),
            ranges: ranges.into_boxed_slice(),
        })
    }

    /// How many arguments the leaf takes.
    // Cost: O(1).
    #[inline]
    pub fn arity(&self) -> usize {
        self.ranges.len()
    }

    /// What parameter `i` holds when it is given `n`: `n`, wrapped to the
    /// parameter's native type when that is too narrow for it. `None` when
    /// that is no machine integer (a negative `uint64`).
    // Cost: O(1).
    #[inline]
    pub fn bound(&self, i: usize, n: i64) -> Option<i64> {
        let &(lo, hi) = self.ranges.get(i)?;
        if (lo..=hi).contains(&n) {
            return Some(n);
        }
        // `hi` is all ones below the type's sign bit.
        let low = n & hi;
        if lo < 0 {
            // The bit above them is the sign.
            Some(if n & (hi + 1) != 0 { low + lo } else { low })
        } else {
            (hi != i64::MAX).then_some(low)
        }
    }

    /// The value of the body for `args`. `None`: some step has no machine
    /// integer for an answer.
    // Cost: O(n), n = ops.
    pub fn run(&self, args: &[i64; MAX_INT_LEAF_PARAMS]) -> Option<i64> {
        let mut stack = [0i64; MAX_INT_LEAF_DEPTH];
        let mut top = 0usize;
        for op in &self.ops {
            let value = match *op {
                IntLeafOp::Param(n) => *args.get(usize::from(n))?,
                IntLeafOp::Const(c) => c,
                IntLeafOp::Negate => {
                    top = top.checked_sub(1)?;
                    stack.get(top)?.checked_neg()?
                }
                IntLeafOp::BitNeg => {
                    top = top.checked_sub(1)?;
                    !*stack.get(top)?
                }
                binary => {
                    top = top.checked_sub(2)?;
                    apply(binary, *stack.get(top)?, *stack.get(top + 1)?)?
                }
            };
            *stack.get_mut(top)? = value;
            top += 1;
        }
        Some(stack[0])
    }
}

/// `a op b`, as the opcode answers it for two `Int`s, when that is a machine
/// integer.
// Cost: O(1).
#[inline]
pub fn apply(op: IntLeafOp, a: i64, b: i64) -> Option<i64> {
    match op {
        IntLeafOp::Add => a.checked_add(b),
        IntLeafOp::Sub => a.checked_sub(b),
        IntLeafOp::Mul => a.checked_mul(b),
        // Floored, as `div` and `mod`; a zero divisor has no quotient here.
        IntLeafOp::Div => {
            let q = a.checked_div(b)?;
            Some(q - i64::from(a % b != 0 && (a < 0) != (b < 0)))
        }
        IntLeafOp::Mod => {
            let r = a.checked_rem(b)?;
            Some(if r != 0 && (r < 0) != (b < 0) {
                r + b
            } else {
                r
            })
        }
        IntLeafOp::Pow => a.checked_pow(u32::try_from(b).ok()?),
        IntLeafOp::BitAnd => Some(a & b),
        IntLeafOp::BitOr => Some(a | b),
        IntLeafOp::BitXor => Some(a ^ b),
        IntLeafOp::ShiftLeft => {
            let r = a.checked_shl(u32::try_from(b).ok()?)?;
            (r >> b == a).then_some(r)
        }
        IntLeafOp::ShiftRight => Some(a >> u32::try_from(b).ok()?.min(63)),
        IntLeafOp::Param(_) | IntLeafOp::Const(_) | IntLeafOp::Negate | IntLeafOp::BitNeg => None,
    }
}

/// The inclusive range of `Int`s a parameter of native integer type `name`
/// takes unchanged; `None` for a name that is no native integer type.
// Cost: O(1).
pub fn native_int_range(name: &str) -> Option<(i64, i64)> {
    let unchanged = |n: i64| {
        crate::native_values::wrap_native_int_value(name, n).map(|v| v.as_int() == Some(n))
    };
    let lo_bits = [63u32, 31, 15, 7];
    if unchanged(-1)? {
        let bits = lo_bits
            .into_iter()
            .find(|bits| unchanged(((1i128 << bits) - 1) as i64) == Some(true))?;
        let hi = ((1i128 << bits) - 1) as i64;
        return Some((-hi - 1, hi));
    }
    let hi = [63u32, 32, 16, 8, 4, 2, 1]
        .into_iter()
        .map(|bits| ((1i128 << bits) - 1) as i64)
        .find(|hi| unchanged(*hi) == Some(true))?;
    Some((0, hi))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn run(ops: &[IntLeafOp], args: [i64; MAX_INT_LEAF_PARAMS]) -> Option<i64> {
        IntLeaf::new(ops.to_vec(), vec![(i64::MIN, i64::MAX); 2])
            .expect("a well-formed leaf")
            .run(&args)
    }

    fn binary(op: IntLeafOp, a: i64, b: i64) -> Option<i64> {
        run(
            &[IntLeafOp::Param(0), IntLeafOp::Param(1), op],
            [a, b, 0, 0],
        )
    }

    #[test]
    fn division_is_floored() {
        for (a, b) in [(7, 2), (-7, 2), (7, -2), (-7, -2), (6, 3), (-6, 3)] {
            let q = binary(IntLeafOp::Div, a, b).unwrap();
            let r = binary(IntLeafOp::Mod, a, b).unwrap();
            assert_eq!(q * b + r, a);
            assert!(r == 0 || (r < 0) == (b < 0));
        }
    }

    #[test]
    fn what_needs_a_wider_integer_has_no_answer() {
        assert_eq!(binary(IntLeafOp::Add, i64::MAX, 1), None);
        assert_eq!(binary(IntLeafOp::Mul, i64::MAX, 2), None);
        assert_eq!(binary(IntLeafOp::Div, 1, 0), None);
        assert_eq!(binary(IntLeafOp::Mod, 1, 0), None);
        assert_eq!(binary(IntLeafOp::Div, i64::MIN, -1), None);
        assert_eq!(binary(IntLeafOp::ShiftLeft, 1, 63), None);
        assert_eq!(binary(IntLeafOp::ShiftLeft, 3, 62), None);
        assert_eq!(binary(IntLeafOp::ShiftLeft, 1, 64), None);
        assert_eq!(binary(IntLeafOp::ShiftLeft, 1, -1), None);
        assert_eq!(binary(IntLeafOp::Pow, 2, 63), None);
        assert_eq!(binary(IntLeafOp::Pow, 2, -1), None);
    }

    #[test]
    fn shifts_keep_the_sign() {
        assert_eq!(binary(IntLeafOp::ShiftLeft, -1, 63), Some(i64::MIN));
        assert_eq!(binary(IntLeafOp::ShiftLeft, -3, 4), Some(-48));
        assert_eq!(binary(IntLeafOp::ShiftRight, -5, 1), Some(-3));
        assert_eq!(binary(IntLeafOp::ShiftRight, -5, 200), Some(-1));
        assert_eq!(binary(IntLeafOp::ShiftRight, 5, 200), Some(0));
    }

    #[test]
    fn a_leaf_has_to_compute() {
        assert!(IntLeaf::new(vec![IntLeafOp::Param(0)], vec![(0, 1)]).is_none());
        assert!(IntLeaf::new(vec![IntLeafOp::Const(1)], vec![]).is_none());
        assert!(IntLeaf::new(vec![IntLeafOp::Add], vec![(0, 1)]).is_none());
        assert!(IntLeaf::new(vec![IntLeafOp::Param(1), IntLeafOp::Negate], vec![(0, 1)]).is_none());
    }

    #[test]
    fn a_native_parameter_wraps_its_argument() {
        for name in [
            "int8", "uint8", "int16", "uint16", "int32", "uint32", "int64", "uint64",
        ] {
            let range = native_int_range(name).unwrap();
            let leaf = IntLeaf::new(vec![IntLeafOp::Param(0), IntLeafOp::Negate], vec![range]);
            let leaf = leaf.unwrap();
            for n in [
                0,
                1,
                -1,
                127,
                128,
                200,
                255,
                256,
                -129,
                65_535,
                65_536,
                1 << 31,
                1 << 32,
                5 << 40,
                i64::MIN,
                i64::MAX,
            ] {
                let bound = crate::native_values::wrap_native_int_value(name, n).unwrap();
                assert_eq!(leaf.bound(0, n), bound.as_int(), "{name} given {n}");
            }
        }
    }

    #[test]
    fn native_ranges() {
        assert_eq!(native_int_range("uint8"), Some((0, 255)));
        assert_eq!(native_int_range("uint32"), Some((0, u32::MAX.into())));
        assert_eq!(native_int_range("uint64"), Some((0, i64::MAX)));
        assert_eq!(native_int_range("int8"), Some((-128, 127)));
        assert_eq!(native_int_range("int"), Some((i64::MIN, i64::MAX)));
        assert_eq!(native_int_range("Int"), None);
    }
}
