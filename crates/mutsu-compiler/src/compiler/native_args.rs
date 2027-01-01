//! Which arguments are native values by the shape of their expression.
//!
//! mutsu carries a native `int` boxed, so a multi dispatch cannot tell it from
//! an `Int` by its value. Rakudo passes a native value for an element of a
//! natively typed array and for native arithmetic, and ranks `multi b(int)`
//! above `multi b(Int)` for it (#23866).

use super::*;

/// The kinds of native value an operator takes and gives.
#[derive(Clone, Copy, PartialEq, Eq)]
enum NativeKind {
    Int,
    Uint,
    Num,
}

/// Which arguments of a call its argument sources mark as native values.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum NativeNotes {
    None,
    /// The ones that are.
    Values,
    /// Those, and a literal beside one ([`Compiler::literal_beside_native`]).
    ValuesAndLiteral,
}

impl NativeKind {
    /// The kind whose operators have a native candidate for `type_name`. A
    /// sized type (`byte`, `int32`) has none: `$byte + 1` is an `Int`.
    // Cost: O(1).
    fn of(type_name: &str) -> Option<Self> {
        match type_name {
            "int" => Some(Self::Int),
            "uint" => Some(Self::Uint),
            "num" => Some(Self::Num),
            _ => None,
        }
    }

    // Cost: O(1).
    fn name(self) -> &'static str {
        match self {
            Self::Int => "int",
            Self::Uint => "uint",
            Self::Num => "num",
        }
    }

    /// Whether the infix `op` over two operands of this kind gives a native
    /// value of it.
    // Cost: O(1).
    fn is_closed_under(self, op: &TokenKind) -> bool {
        match self {
            // `$u + 1` of a `uint` is an `Int`.
            Self::Uint => false,
            Self::Int => {
                matches!(
                    op,
                    TokenKind::Plus
                        | TokenKind::Minus
                        | TokenKind::Star
                        | TokenKind::StarStar
                        | TokenKind::Percent
                        | TokenKind::BitAnd
                        | TokenKind::BitOr
                        | TokenKind::BitXor
                        | TokenKind::BitShiftLeft
                        | TokenKind::BitShiftRight
                ) || matches!(op, TokenKind::Ident(name) if matches!(name.as_str(), "div" | "gcd" | "lcm"))
            }
            Self::Num => matches!(op, TokenKind::Plus | TokenKind::Minus | TokenKind::Star),
        }
    }
}

/// A natively typed attribute.
#[derive(Debug, Clone)]
pub(super) struct NativeAttribute {
    pub(super) ty: String,
    /// `has int $x`, also read as `$x`: Rakudo computes with it as an `Int`.
    pub(super) is_alias: bool,
}

impl Compiler {
    /// The natively typed attributes a type body declares, as
    /// `native_attributes` keeps them.
    // Cost: O(s), s = the body's top-level statements.
    pub(super) fn native_attributes_of(body: &[Stmt]) -> HashMap<String, NativeAttribute> {
        crate::ast::scope_members(body)
            .filter_map(|stmt| match stmt {
                Stmt::HasDecl {
                    name,
                    sigil,
                    type_constraint: Some(ty),
                    is_alias,
                    ..
                } if crate::native_types::is_native_array_element_type(ty) => {
                    let key = match sigil {
                        '$' => format!("!{name}"),
                        '@' => format!("@!{name}"),
                        _ => return None,
                    };
                    let attribute = NativeAttribute {
                        ty: ty.clone(),
                        is_alias: *is_alias,
                    };
                    Some((key, attribute))
                }
                _ => None,
            })
            .collect()
    }

    /// The native type of the attribute whose variable is `name` (`!x`).
    // Cost: O(1).
    pub(super) fn native_attribute_type(&self, name: &str) -> Option<&String> {
        self.native_attributes
            .get(name)
            .map(|attribute| &attribute.ty)
    }

    /// The constant of the method `name` of a call with `args`. A call that
    /// passes native values gets one of its own, which carries them
    /// (`CompiledCode::native_method_args`): the call op keeps the shape its
    /// fast paths read.
    // Cost: O(n), n = AST nodes of the arguments.
    pub(super) fn add_method_name_constant(&mut self, name: &Symbol, args: &[Expr]) -> u32 {
        let method = Value::str(name.resolve());
        let natives: crate::opcode::NativeArgs = args
            .iter()
            .enumerate()
            .filter(|(_, arg)| !Self::is_named_arg_expr(arg))
            .filter_map(|(i, arg)| Some((i as u32, Symbol::intern(self.method_arg_type(arg)?))))
            .collect();
        // A `|EXPR` argument moves the positions of the ones after it.
        if natives.is_empty() || args.iter().any(Self::is_slip_interpolation_arg) {
            return self.code.add_constant(method);
        }
        let idx = self.code.add_unshared_constant(method);
        self.code.native_method_args.push((idx, natives));
        idx
    }

    /// The native element type of `@name[index]`, when the array has one and
    /// the subscript picks one element.
    // Cost: O(1).
    fn native_element_type(&self, target: &Expr, index: &Expr) -> Option<&str> {
        let Expr::ArrayVar(name) = target else {
            return None;
        };
        let array = format!("@{name}");
        let element = self.declared_or_viewed_type(&array)?;
        (crate::native_types::is_native_array_element_type(element)
            && assigned_element::is_single_subscript(index))
        .then_some(element.as_str())
    }

    /// The native type of `arg` when it is one element of a natively typed
    /// array.
    // Cost: O(d), d = dimensions of the subscript.
    pub(super) fn native_element_arg_type(&self, arg: &Expr) -> Option<&str> {
        match arg {
            Expr::Index {
                target,
                index,
                is_positional: true,
                ..
            } => self.native_element_type(target, index),
            Expr::MultiDimIndex {
                target, dimensions, ..
            } => dimensions
                .iter()
                .map(|index| self.native_element_type(target, index))
                .reduce(Option::and)
                .flatten(),
            _ => None,
        }
    }

    /// Whether `arg` is an operation over native operands with a native result:
    /// `$u + 1`, `($u + 1) * $v`, `$f * 2e0`, or `($u)`. A
    /// prefix `-` and `~` alone, and `$s ~ "b"`, give a boxed value in a routine
    /// in Rakudo (its optimizer unboxes some at the unit level). One operand at least
    /// is a native variable or element; the others may be literals.
    // Cost: O(n), n = operands of the expression.
    pub(super) fn is_native_arithmetic_arg(&self, arg: &Expr) -> bool {
        self.native_arithmetic_arg_type(arg).is_some()
    }

    /// The native type [`Self::is_native_arithmetic_arg`] finds.
    // Cost: O(n), n = operands of the expression.
    pub(super) fn native_arithmetic_arg_type(&self, arg: &Expr) -> Option<&'static str> {
        if let Expr::Call { name, args, .. } = arg.peel_parens() {
            return self.nqp_result_type(name.as_str(), args);
        }
        // A unit that declares an operator may have replaced this one.
        if !self.const_fold_enabled() {
            return None;
        }
        let mut kind = None;
        let mut has_native = false;
        let mut has_int_literal = false;
        let mut operators = Vec::new();
        let mut pending = vec![arg];
        while let Some(expr) = pending.pop() {
            let operand = match expr.peel_parens() {
                Expr::Binary {
                    left, op, right, ..
                } => {
                    operators.push(op);
                    pending.extend([left.as_ref(), right.as_ref()]);
                    continue;
                }
                // `-$u + 1`, not `-$u` alone.
                Expr::Unary {
                    op: TokenKind::Minus | TokenKind::Plus | TokenKind::IntBitNeg,
                    expr,
                    ..
                } if !operators.is_empty() => {
                    pending.push(expr.as_ref());
                    continue;
                }
                Expr::Literal(value) | Expr::LiteralSrc(value, _) => match value.view() {
                    // An `int` or a `uint` operand, as the others are.
                    crate::ast::LitView::Int(_) => {
                        has_int_literal = true;
                        continue;
                    }
                    crate::ast::LitView::Num(_) => NativeKind::Num,
                    _ => return None,
                },
                Expr::Var(name) => {
                    let native = self.native_kind_of_variable(name)?;
                    has_native = true;
                    native
                }
                Expr::Index {
                    target,
                    index,
                    is_positional: true,
                    ..
                } => {
                    let native = self
                        .native_element_type(target, index)
                        .and_then(NativeKind::of)?;
                    has_native = true;
                    native
                }
                _ => return None,
            };
            if kind.is_some_and(|kind| kind != operand) {
                return None;
            }
            kind = Some(operand);
        }
        let is_native = has_native
            && (!operators.is_empty() || matches!(arg, Expr::Grouped(_)))
            && !(has_int_literal && !matches!(kind, Some(NativeKind::Int | NativeKind::Uint)))
            && kind.is_some_and(|kind| operators.iter().all(|op| kind.is_closed_under(op)));
        is_native.then_some(kind?.name())
    }

    /// What the call of a code value notes about its native arguments;
    /// `values`: the ones that are native values.
    // Cost: O(n), n = AST nodes of the arguments.
    pub(super) fn value_call_notes(&self, args: &[Expr], values: bool) -> NativeNotes {
        if args.iter().any(|arg| matches!(arg, Expr::Var(_)))
            && self.literal_beside_native(args).is_some()
        {
            NativeNotes::ValuesAndLiteral
        } else if values {
            NativeNotes::Values
        } else {
            NativeNotes::None
        }
    }

    /// The position and the native type of the literal of the two-argument call
    /// `f($i, 1)` with a native `$i` of the literal's kind: Rakudo passes it as
    /// that type.
    // Cost: O(n), n = AST nodes of the arguments.
    pub(super) fn literal_beside_native(&self, args: &[Expr]) -> Option<(usize, &'static str)> {
        let [first, second] = args else {
            return None;
        };
        let literal = |arg: &Expr| match arg.peel_parens() {
            Expr::Literal(value) | Expr::LiteralSrc(value, _) => match value.view() {
                crate::ast::LitView::Int(_) => Some("int"),
                crate::ast::LitView::Num(_) => Some("num"),
                crate::ast::LitView::Str(_) => Some("str"),
                _ => None,
            },
            _ => None,
        };
        let (at, native, beside) = match (literal(first), literal(second)) {
            (Some(native), None) => (0, native, second),
            (None, Some(native)) => (1, native, first),
            _ => return None,
        };
        (self.native_arg_type(beside) == Some(native)).then_some((at, native))
    }

    /// The native type of the argument `arg` of a method call. `$c ?? $i !! $n`
    /// is native when the branch it takes is: one native branch is enough to
    /// call it so (a `multi sub` takes the value for a boxed one).
    // Cost: O(n), n = AST nodes of the argument.
    // ast-walkers: allow -- follows the value of the argument into its
    // branches only, not into the subexpressions.
    fn method_arg_type<'a>(&'a self, arg: &'a Expr) -> Option<&'a str> {
        match arg.peel_parens() {
            Expr::Ternary {
                then_expr,
                else_expr,
                ..
            } => self
                .method_arg_type(then_expr)
                .or_else(|| self.method_arg_type(else_expr)),
            _ => self.native_arg_type(arg),
        }
    }

    /// The native type of the value the nqp op call `name(args)` gives: that of
    /// the op, or, for one that answers an operand, of the operand.
    // Cost: O(n), n = AST nodes of the arguments.
    fn nqp_result_type(&self, name: &str, args: &[Expr]) -> Option<&'static str> {
        let op = name.strip_prefix("nqp::")?;
        match (op, args) {
            ("if" | "unless", [_, then, otherwise]) => {
                let kinds = [then, otherwise].map(|branch| self.nqp_operand_type(branch));
                // A literal beside a native value is taken as that type.
                match kinds {
                    [Some(a), Some(b)] => (a == b).then_some(a),
                    [Some(a), None] if matches!(otherwise, Expr::Literal(_)) => Some(a),
                    [None, Some(b)] if matches!(then, Expr::Literal(_)) => Some(b),
                    _ => None,
                }
            }
            ("bind", [target, _]) => self.nqp_operand_type(target),
            ("stmts", [.., last]) => self.nqp_operand_type(last),
            _ => nqp_op_type(op),
        }
    }

    /// The native type of an operand of an nqp op.
    // Cost: O(n), n = AST nodes of the operand.
    fn nqp_operand_type(&self, operand: &Expr) -> Option<&'static str> {
        crate::native_types::native_family(self.native_arg_type(operand)?)
    }

    /// Whether the scalar `name` is a native one, which has no container.
    // Cost: O(1).
    pub(super) fn is_native_scalar(&self, name: &str) -> bool {
        self.native_kind_of_variable(name).is_some()
    }

    /// The native kind of the scalar `name`.
    // Cost: O(1).
    fn native_kind_of_variable(&self, name: &str) -> Option<NativeKind> {
        // Not of an alias: `$_ + 1` over a `my int @n` is an `Int`.
        NativeKind::of(
            self.local_types
                .get(name)
                .or_else(|| self.native_attribute_type(name))
                .map(String::as_str)
                .or_else(|| self.type_in_scopes_around(name))?,
        )
    }
}

/// The native type of the value the nqp op `op` gives; `None` for one that
/// gives an object.
// Cost: O(1).
fn nqp_op_type(op: &str) -> Option<&'static str> {
    // The comparisons answer an `int` whatever they compare.
    if let Some((test, "i" | "u" | "n" | "s" | "I")) = op.rsplit_once('_')
        && matches!(
            test,
            "iseq" | "isne" | "islt" | "isle" | "isgt" | "isge" | "cmp"
        )
    {
        return Some("int");
    }
    match op {
        "add_i" | "sub_i" | "mul_i" | "div_i" | "mod_i" | "neg_i" | "abs_i" | "gcd_i" | "lcm_i"
        | "bitand_i" | "bitor_i" | "bitxor_i" | "bitneg_i" | "bitshiftl_i" | "bitshiftr_i"
        | "not_i" | "unbox_i" | "atpos_i" | "push_i" | "pop_i" | "shift_i" | "bindpos_i"
        | "eqaddr" | "istype" | "isconcrete" | "isnull" | "isnull_s" | "istrue" | "isfalse"
        | "islist" | "ishash" | "isint" | "isnum" | "isstr" | "existskey" | "existspos"
        | "elems" | "chars" | "codes" | "ord" | "ordat" | "ordfirst" | "ordbaseat" | "getcp_s"
        | "index" | "rindex" | "eqat" | "iscclass" | "findcclass" | "findnotcclass"
        | "coerce_si" | "coerce_ni" | "objectid" | "where" | "isprime_I" | "bool_I" => Some("int"),
        "unbox_u" | "time" => Some("uint"),
        "add_n" | "sub_n" | "mul_n" | "div_n" | "neg_n" | "abs_n" | "pow_n" | "sqrt_n"
        | "floor_n" | "ceil_n" | "sin_n" | "cos_n" | "exp_n" | "log_n" | "unbox_n" | "atpos_n"
        | "time_n" | "rand_n" | "coerce_in" | "tonum_I" => Some("num"),
        "concat" | "substr" | "chr" | "uc" | "lc" | "tc" | "fc" | "flip" | "join" | "x"
        | "unbox_s" | "atpos_s" | "replace" | "escape" | "coerce_is" | "strfromname" | "push_s"
        | "shift_s" | "pop_s" | "sha1" | "cwd" | "null_s" | "iterkey_s" | "tostr_I"
        | "reprname" => Some("str"),
        _ => None,
    }
}
