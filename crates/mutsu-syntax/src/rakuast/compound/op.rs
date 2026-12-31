use super::*;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CompoundAssignOp {
    Comma,
    DefinedOr,
    LogicalOr,
    LogicalAnd,
    Add,
    Sub,
    Concat,
    Mul,
    Div,
    Mod,
    Power,
    Repeat,
    ListRepeat,
    BitOr,
    BitAnd,
    BitXor,
    BitShiftLeft,
    BitShiftRight,
    Min,
    Max,
    KeywordOr,
    KeywordAnd,
    KeywordXor,
    Orelse,
    Andthen,
    Notandthen,
    IntDiv,
    Lcm,
    Gcd,
    StrBitAnd,
    StrBitOr,
    StrBitXor,
    StrShiftLeft,
    StrShiftRight,
    BoolBitAnd,
    BoolBitOr,
    BoolBitXor,
    XorXor,
    JuncAny,
    JuncAll,
    JuncOne,
    /// `(|)=`, `∪=`, ...
    Set(super::set::SetAssignOp),
}

impl CompoundAssignOp {
    /// Whether the operator can stop at its left operand, in which case
    /// `lhs OP= rhs` neither evaluates `rhs` nor stores.
    // Cost: O(1).
    pub fn is_short_circuit(self) -> bool {
        matches!(
            self,
            Self::KeywordOr
                | Self::KeywordAnd
                | Self::LogicalOr
                | Self::LogicalAnd
                | Self::DefinedOr
                | Self::Orelse
                | Self::Andthen
                | Self::Notandthen
        )
    }

    /// Whether the operator thunks its right operand, which is then a priming
    /// scope of its own: `$a //= *-1` stores the WhateverCode.
    // Cost: O(1).
    pub fn is_thunky(self) -> bool {
        self.is_short_circuit() || matches!(self, Self::XorXor | Self::KeywordXor)
    }

    /// The word-form loose logical/flow operators (`or`, `and`, `xor`, `orelse`,
    /// `andthen`, `notandthen`) are LOOSER than the comma when combined with `=`,
    /// so their `op=` variants are LIST-assignment operators: the RHS absorbs the
    /// whole comma list. `$a or= 3, 4` parses as `$a or= (3, 4)`, whereas the
    /// symbol-form `$a ||= 3, 4` is item-assignment: `($a ||= 3), 4`.
    pub fn is_list_precedence(self) -> bool {
        matches!(
            self,
            CompoundAssignOp::KeywordOr
                | CompoundAssignOp::KeywordAnd
                | CompoundAssignOp::KeywordXor
                | CompoundAssignOp::Orelse
                | CompoundAssignOp::Andthen
                | CompoundAssignOp::Notandthen
        )
    }

    pub fn symbol(self) -> &'static str {
        match self {
            CompoundAssignOp::Comma => ",=",
            CompoundAssignOp::DefinedOr => "//=",
            CompoundAssignOp::LogicalOr => "||=",
            CompoundAssignOp::LogicalAnd => "&&=",
            CompoundAssignOp::Add => "+=",
            CompoundAssignOp::Sub => "-=",
            CompoundAssignOp::Concat => "~=",
            CompoundAssignOp::Mul => "*=",
            CompoundAssignOp::Div => "/=",
            CompoundAssignOp::Mod => "%=",
            CompoundAssignOp::Power => "**=",
            CompoundAssignOp::Repeat => "x=",
            CompoundAssignOp::ListRepeat => "xx=",
            CompoundAssignOp::BitOr => "+|=",
            CompoundAssignOp::BitAnd => "+&=",
            CompoundAssignOp::BitXor => "+^=",
            CompoundAssignOp::BitShiftLeft => "+<=",
            CompoundAssignOp::BitShiftRight => "+>=",
            CompoundAssignOp::Min => "min=",
            CompoundAssignOp::Max => "max=",
            CompoundAssignOp::KeywordOr => "or=",
            CompoundAssignOp::KeywordAnd => "and=",
            CompoundAssignOp::KeywordXor => "xor=",
            CompoundAssignOp::Orelse => "orelse=",
            CompoundAssignOp::Andthen => "andthen=",
            CompoundAssignOp::Notandthen => "notandthen=",
            CompoundAssignOp::IntDiv => "div=",
            CompoundAssignOp::Lcm => "lcm=",
            CompoundAssignOp::Gcd => "gcd=",
            CompoundAssignOp::StrBitAnd => "~&=",
            CompoundAssignOp::StrBitOr => "~|=",
            CompoundAssignOp::StrBitXor => "~^=",
            CompoundAssignOp::StrShiftLeft => "~<=",
            CompoundAssignOp::StrShiftRight => "~>=",
            CompoundAssignOp::BoolBitAnd => "?&=",
            CompoundAssignOp::BoolBitOr => "?|=",
            CompoundAssignOp::BoolBitXor => "?^=",
            CompoundAssignOp::XorXor => "^^=",
            CompoundAssignOp::JuncAny => "|=",
            CompoundAssignOp::JuncAll => "&=",
            CompoundAssignOp::JuncOne => "^=",
            CompoundAssignOp::Set(op) => op.symbol(),
        }
    }

    /// Convert from the base operator name (without `=` suffix) to a CompoundAssignOp.
    pub fn from_op_name(name: &str) -> Option<Self> {
        match name {
            "+" => Some(CompoundAssignOp::Add),
            "-" => Some(CompoundAssignOp::Sub),
            "~" => Some(CompoundAssignOp::Concat),
            "*" => Some(CompoundAssignOp::Mul),
            "/" => Some(CompoundAssignOp::Div),
            "%" => Some(CompoundAssignOp::Mod),
            "**" => Some(CompoundAssignOp::Power),
            "//" => Some(CompoundAssignOp::DefinedOr),
            "||" => Some(CompoundAssignOp::LogicalOr),
            "&&" => Some(CompoundAssignOp::LogicalAnd),
            "," => Some(CompoundAssignOp::Comma),
            "x" => Some(CompoundAssignOp::Repeat),
            "xx" => Some(CompoundAssignOp::ListRepeat),
            "+|" => Some(CompoundAssignOp::BitOr),
            "+&" => Some(CompoundAssignOp::BitAnd),
            "+^" => Some(CompoundAssignOp::BitXor),
            "+<" => Some(CompoundAssignOp::BitShiftLeft),
            "+>" => Some(CompoundAssignOp::BitShiftRight),
            "min" => Some(CompoundAssignOp::Min),
            "max" => Some(CompoundAssignOp::Max),
            "or" => Some(CompoundAssignOp::KeywordOr),
            "and" => Some(CompoundAssignOp::KeywordAnd),
            "xor" => Some(CompoundAssignOp::KeywordXor),
            "orelse" => Some(CompoundAssignOp::Orelse),
            "andthen" => Some(CompoundAssignOp::Andthen),
            "notandthen" => Some(CompoundAssignOp::Notandthen),
            "div" => Some(CompoundAssignOp::IntDiv),
            "lcm" => Some(CompoundAssignOp::Lcm),
            "gcd" => Some(CompoundAssignOp::Gcd),
            "~&" => Some(CompoundAssignOp::StrBitAnd),
            "~|" => Some(CompoundAssignOp::StrBitOr),
            "~^" => Some(CompoundAssignOp::StrBitXor),
            "~<" => Some(CompoundAssignOp::StrShiftLeft),
            "~>" => Some(CompoundAssignOp::StrShiftRight),
            "?&" => Some(CompoundAssignOp::BoolBitAnd),
            "?|" => Some(CompoundAssignOp::BoolBitOr),
            "?^" => Some(CompoundAssignOp::BoolBitXor),
            "^^" => Some(CompoundAssignOp::XorXor),
            _ => super::set::SetAssignOp::from_spelling(name).map(CompoundAssignOp::Set),
        }
    }

    pub fn token_kind(self) -> TokenKind {
        match self {
            CompoundAssignOp::Comma => TokenKind::Comma,
            CompoundAssignOp::DefinedOr => TokenKind::SlashSlash,
            CompoundAssignOp::LogicalOr => TokenKind::OrOr,
            CompoundAssignOp::LogicalAnd => TokenKind::AndAnd,
            CompoundAssignOp::Add => TokenKind::Plus,
            CompoundAssignOp::Sub => TokenKind::Minus,
            CompoundAssignOp::Concat => TokenKind::Tilde,
            CompoundAssignOp::Mul => TokenKind::Star,
            CompoundAssignOp::Div => TokenKind::Slash,
            CompoundAssignOp::Mod => TokenKind::Percent,
            CompoundAssignOp::Power => TokenKind::StarStar,
            CompoundAssignOp::Repeat => TokenKind::Ident("x".to_string()),
            CompoundAssignOp::ListRepeat => TokenKind::Ident("xx".to_string()),
            CompoundAssignOp::BitOr => TokenKind::BitOr,
            CompoundAssignOp::BitAnd => TokenKind::BitAnd,
            CompoundAssignOp::BitXor => TokenKind::BitXor,
            CompoundAssignOp::BitShiftLeft => TokenKind::BitShiftLeft,
            CompoundAssignOp::BitShiftRight => TokenKind::BitShiftRight,
            CompoundAssignOp::Min => TokenKind::Ident("min".to_string()),
            CompoundAssignOp::Max => TokenKind::Ident("max".to_string()),
            CompoundAssignOp::KeywordOr => TokenKind::OrWord,
            CompoundAssignOp::KeywordAnd => TokenKind::AndAnd,
            CompoundAssignOp::KeywordXor => TokenKind::XorXor,
            CompoundAssignOp::Orelse => TokenKind::OrElse,
            CompoundAssignOp::Andthen => TokenKind::AndThen,
            CompoundAssignOp::Notandthen => TokenKind::NotAndThen,
            CompoundAssignOp::IntDiv => TokenKind::Ident("div".to_string()),
            CompoundAssignOp::Lcm => TokenKind::Ident("lcm".to_string()),
            CompoundAssignOp::Gcd => TokenKind::Ident("gcd".to_string()),
            CompoundAssignOp::StrBitAnd => TokenKind::StrBitAnd,
            CompoundAssignOp::StrBitOr => TokenKind::StrBitOr,
            CompoundAssignOp::StrBitXor => TokenKind::StrBitXor,
            CompoundAssignOp::StrShiftLeft => TokenKind::StrShiftLeft,
            CompoundAssignOp::StrShiftRight => TokenKind::StrShiftRight,
            CompoundAssignOp::BoolBitAnd => TokenKind::BoolBitAnd,
            CompoundAssignOp::BoolBitOr => TokenKind::BoolBitOr,
            CompoundAssignOp::BoolBitXor => TokenKind::BoolBitXor,
            CompoundAssignOp::XorXor => TokenKind::XorXor,
            CompoundAssignOp::JuncAny => TokenKind::Pipe,
            CompoundAssignOp::JuncAll => TokenKind::Ampersand,
            CompoundAssignOp::JuncOne => TokenKind::Caret,
            CompoundAssignOp::Set(op) => op.token_kind(),
        }
    }
}

/// Wrap the LHS of a desugared `$x OP= $y` in the METAOP_ASSIGN identity
/// substitution for the *arithmetic* operators.
///
/// `$x OP= $y` never applies the base infix to an undefined `$x`: rakudo's
/// `METAOP_ASSIGN` substitutes the operator's zero-argument value first (`0`
/// for `+`/`-`, `1` for `*`/`**`) and throws for the operators that have no
/// zero-argument candidate (`/`, `%`). Isolating that here is what lets the
/// bare infix ops stay strict about type-object operands — `Int + 1` throws
/// `X::Numeric::Uninitialized`, while `my Int $a; $a += 1` still yields `1`.
///
/// Emitted as a synthetic prefix op rather than a `defined($x) ?? $x !! 0`
/// ternary so the substitution costs one opcode instead of a `defined` call
/// plus a branch, and so the LHS expression is evaluated exactly once.
fn autoviv_compound_lhs(lhs: Expr, op: CompoundAssignOp) -> Expr {
    let identity = match op {
        CompoundAssignOp::Set(set) => return autoviv_set_compound_lhs(lhs, &set.token_kind()),
        CompoundAssignOp::Add
        | CompoundAssignOp::Sub
        | CompoundAssignOp::BitOr
        | CompoundAssignOp::BitXor => MetaAssignIdentity::Zero,
        CompoundAssignOp::BitAnd => MetaAssignIdentity::AllBits,
        CompoundAssignOp::BitShiftLeft => MetaAssignIdentity::NoZeroArgShiftLeft,
        CompoundAssignOp::BitShiftRight => MetaAssignIdentity::NoZeroArgShiftRight,
        CompoundAssignOp::Lcm => MetaAssignIdentity::NoZeroArgLcm,
        CompoundAssignOp::Repeat => MetaAssignIdentity::NoZeroArgRepeat,
        CompoundAssignOp::Mul | CompoundAssignOp::Power => MetaAssignIdentity::One,
        CompoundAssignOp::Concat => MetaAssignIdentity::EmptyStr,
        CompoundAssignOp::Div => MetaAssignIdentity::NoZeroArgDiv,
        CompoundAssignOp::Mod => MetaAssignIdentity::NoZeroArgMod,
        CompoundAssignOp::IntDiv => MetaAssignIdentity::TooFewPositionals,
        CompoundAssignOp::Gcd => MetaAssignIdentity::NoZeroArgGcd,
        CompoundAssignOp::Max => MetaAssignIdentity::NegativeInfinity,
        CompoundAssignOp::Min => MetaAssignIdentity::PositiveInfinity,
        CompoundAssignOp::Comma if !matches!(lhs, Expr::ArrayVar(_) | Expr::HashVar(_)) => {
            MetaAssignIdentity::EmptyList
        }
        _ => return lhs,
    };
    Expr::Unary {
        op: TokenKind::MetaAssignIdentity(identity),
        expr: Box::new(lhs),
        word: false,
    }
}

/// [`autoviv_compound_lhs`] for an infix called by name (`mod=`, `%%=`):
/// neither has a zero-argument candidate. `minmax=` starts at `Inf..-Inf`.
// Cost: O(1).
pub fn autoviv_routine_compound_lhs(lhs: Expr, op: &str) -> Expr {
    let identity = match op {
        "mod" => MetaAssignIdentity::TooFewPositionals,
        "%%" => MetaAssignIdentity::NoZeroArgDivisible,
        "minmax" => MetaAssignIdentity::EmptyMinmax,
        _ => return lhs,
    };
    if matches!(lhs, Expr::ArrayVar(_) | Expr::HashVar(_)) {
        return lhs;
    }
    Expr::Unary {
        op: TokenKind::MetaAssignIdentity(identity),
        expr: Box::new(lhs),
        word: false,
    }
}

/// [`autoviv_compound_lhs`] for `$x [Rop]= $y`: a reversed operator has the
/// zero-argument value of the operator it reverses. `$x [mod]= $y` is
/// `$x mod= $y`.
// Cost: O(n), n = length of the operator.
pub fn autoviv_reversed_lhs(lhs: Expr, meta: &str, op: &str) -> Expr {
    if matches!(lhs, Expr::ArrayVar(_) | Expr::HashVar(_)) {
        return lhs;
    }
    if meta == "reduce" {
        return autoviv_routine_compound_lhs(lhs, op);
    }
    if meta != "R" {
        return lhs;
    }
    let mut base = op;
    loop {
        // The zero-argument value of `%%` is a failure, which `$x %%= 3`
        // raises. The reversed operator divides by it and answers its own.
        if base == "%%" {
            return lhs;
        }
        if let Some(op) = CompoundAssignOp::from_op_name(base) {
            return autoviv_compound_lhs(lhs, op);
        }
        match base.strip_prefix('R') {
            Some(inner) if !inner.is_empty() => base = inner,
            _ => return autoviv_routine_compound_lhs(lhs, base),
        }
    }
}

/// [`autoviv_compound_lhs`] for the set operators, which the parser carries as
/// a raw `TokenKind` rather than a `CompoundAssignOp`: an undefined `$s` in
/// `$s ∪= x` is replaced by the operator's zero-argument value (`set()` /
/// `bag()`), exactly as rakudo's `METAOP_ASSIGN` does. The operators
/// themselves then take `Any`, `Nil` and `""` operands as ordinary elements
/// (#9481).
pub fn autoviv_set_compound_lhs(lhs: Expr, op: &TokenKind) -> Expr {
    let identity = match op {
        TokenKind::SetUnion
        | TokenKind::SetIntersect
        | TokenKind::SetDiff
        | TokenKind::SetSymDiff => MetaAssignIdentity::EmptySet,
        TokenKind::SetAddition | TokenKind::SetMultiply => MetaAssignIdentity::EmptyBag,
        TokenKind::Ident(name) if matches!(name.as_str(), "∪" | "∩" | "∖" | "⊖") => {
            MetaAssignIdentity::EmptySet
        }
        TokenKind::Ident(name) if matches!(name.as_str(), "⊎" | "⊍") => {
            MetaAssignIdentity::EmptyBag
        }
        _ => return lhs,
    };
    Expr::Unary {
        op: TokenKind::MetaAssignIdentity(identity),
        expr: Box::new(lhs),
        word: false,
    }
}

/// Which value of the LHS makes a short-circuiting compound assignment KEEP
/// the current value instead of storing the RHS.
#[derive(Clone, Copy)]
pub enum ShortCircuitKeep {
    /// `//=` keeps a DEFINED LHS.
    Defined,
    /// `||=` keeps a TRUE LHS.
    True,
    /// `&&=` keeps a FALSE LHS.
    False,
    /// `andthen=` keeps an UNDEFINED LHS, and answers `Empty`.
    Undefined,
    /// `notandthen=` keeps a DEFINED LHS, and answers `Empty`.
    DefinedAsEmpty,
}

impl ShortCircuitKeep {
    /// What the assignment answers when it keeps the LHS `kept`.
    // Cost: O(1).
    pub fn answer(self, kept: Expr) -> Expr {
        match self {
            Self::Undefined | Self::DefinedAsEmpty => {
                Expr::Literal(crate::ast::Literal::empty_slip())
            }
            Self::Defined | Self::True | Self::False => kept,
        }
    }
}

/// The short-circuit rule for an op, or `None` when the op always stores.
pub fn short_circuit_keep(op: CompoundAssignOp) -> Option<ShortCircuitKeep> {
    match op {
        CompoundAssignOp::DefinedOr | CompoundAssignOp::Orelse => Some(ShortCircuitKeep::Defined),
        CompoundAssignOp::LogicalOr | CompoundAssignOp::KeywordOr => Some(ShortCircuitKeep::True),
        CompoundAssignOp::LogicalAnd | CompoundAssignOp::KeywordAnd => {
            Some(ShortCircuitKeep::False)
        }
        CompoundAssignOp::Andthen => Some(ShortCircuitKeep::Undefined),
        CompoundAssignOp::Notandthen => Some(ShortCircuitKeep::DefinedAsEmpty),
        _ => None,
    }
}

/// The test a short-circuit compound assignment applies to its (already
/// evaluated) LHS, and whether a TRUE test means KEEP.
pub fn short_circuit_test(keep: ShortCircuitKeep, lhs: Expr) -> (Expr, bool) {
    match keep {
        ShortCircuitKeep::Defined
        | ShortCircuitKeep::DefinedAsEmpty
        | ShortCircuitKeep::Undefined => (
            Expr::Call {
                name: Symbol::intern("defined"),
                args: vec![lhs],
                listop: false,
            },
            !matches!(keep, ShortCircuitKeep::Undefined),
        ),
        ShortCircuitKeep::True => (lhs, true),
        // `&&=` STORES when the LHS is true.
        ShortCircuitKeep::False => (lhs, false),
    }
}

/// The name `target` is stored under when it is a plain `$`, `@` or `%`
/// variable, as `Expr::AssignExpr` takes it.
// Cost: O(n), n = length of the name.
pub fn plain_variable_name(target: &Expr) -> Option<String> {
    match target {
        Expr::Var(name) => Some(name.clone()),
        Expr::ArrayVar(name) => Some(format!("@{name}")),
        Expr::HashVar(name) => Some(format!("%{name}")),
        _ => None,
    }
}

/// Build `$x //= v` / `$x ||= v` / `$x &&= v` as a real short circuit that does
/// NOT store when the current value is kept.
///
/// Rakudo defines these as `$x // ($x = v)`, not as `$x = ($x // v)`: when the
/// short circuit keeps the LHS, no assignment happens at all. That is
/// observable whenever the LHS is not assignable — `my $x := 42; $x //= 5`
/// succeeds in Rakudo (nothing is stored) while `my $x := Any; $x //= 5`
/// throws, and a `Proxy` LHS must not see a spurious `STORE`. The flat
/// `$x = ($x // v)` desugar stored unconditionally, so it rejected the
/// no-op case and, in `($x //= 42) += 10`, reported the *inner* assignment's
/// error instead of letting the outer metaop fail on the returned value
/// (roast S03-metaops/misc.t "failure modes").
///
/// Only plain named variables take this shape; subscript/attribute targets
/// keep the flat desugar (they have their own lvalue machinery). An `@` or `%`
/// variable is its own container, so it is the answer that keeps it: `//=` of
/// an `is Map` variable stores nothing and so refuses nothing.
// Cost: O(n), n = size of `lhs` and `rhs`.
pub fn short_circuit_compound_assign_expr(
    name: &str,
    lhs: Expr,
    op: CompoundAssignOp,
    rhs: Expr,
) -> Option<Expr> {
    let keep = short_circuit_keep(op)?;
    let tmp_name = format!(
        "__mutsu_compound_lhs_{}",
        TMP_INDEX_COUNTER.fetch_add(1, Ordering::Relaxed)
    );
    let tmp_var = Expr::Var(tmp_name.clone());
    // A term is what it is bound to, container or value.
    let itself =
        (name.starts_with(['@', '%']) || matches!(lhs, Expr::BareWord(_))).then(|| lhs.clone());
    // Evaluate the LHS exactly once into a temp, then test the temp.
    let (test, true_means_keep) = short_circuit_test(keep, tmp_var.clone());
    let cond = Expr::desugar_block(vec![
        Stmt::VarDecl {
            marks: Default::default(),
            anonymous: false,
            name: tmp_name,
            expr: lhs,
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: false,
            constant: None,
            bind: None,
            where_constraint: None,
        },
        Stmt::Expr(test),
    ]);
    let store = Expr::AssignExpr {
        name: name.to_string(),
        expr: Box::new(rhs),
        is_bind: false,
    };
    // What the KEEP branch yields depends on whether the LHS has a container:
    // rakudo returns the *container* when there is one (so
    // `my $a = 52; ($a //= 42) += 10` leaves 62 in `$a`) and the bare *value*
    // when there is not (so `my $a := 42; ($a //= 42) += 10` dies with
    // X::Assignment::RO on the returned value). A read-only parameter still
    // has a container; an outer assignment through it raises X::AdHoc.
    // Only the runtime knows which,
    // so branch on it: the lvalue arm is a plain `Var`, which an outer compound
    // assignment's ternary distribution writes through, while the value arm is
    // a `DoBlock` that the same distribution treats as a non-lvalue and turns
    // into the RO error. Both roast S03-metaops/misc.t subtests
    // ("cover metaop call simplification optimization" and "failure modes")
    // pin exactly this split.
    let keep_value = match &itself {
        Some(variable) => variable.clone(),
        None => Expr::Ternary {
            cond: Box::new(Expr::Call {
                name: Symbol::intern("__mutsu_var_has_container"),
                args: vec![Expr::Literal(crate::ast::Literal::str(name.to_string()))],
                listop: false,
            }),
            then_expr: Box::new(Expr::Var(name.to_string())),
            else_expr: Box::new(Expr::desugar_block(vec![Stmt::Expr(tmp_var)])),
        },
    };
    let kept = keep.answer(keep_value);
    let (then_expr, else_expr) = if true_means_keep {
        (kept, store)
    } else {
        (store, kept)
    };
    Some(Expr::Ternary {
        cond: Box::new(cond),
        then_expr: Box::new(then_expr),
        else_expr: Box::new(else_expr),
    })
}

pub fn compound_assigned_value_expr(lhs: Expr, op: CompoundAssignOp, rhs: Expr) -> Expr {
    if matches!(op, CompoundAssignOp::DefinedOr) {
        let tmp_name = format!(
            "__mutsu_compound_lhs_{}",
            TMP_INDEX_COUNTER.fetch_add(1, Ordering::Relaxed)
        );
        let tmp_var = Expr::Var(tmp_name.clone());
        Expr::Ternary {
            cond: Box::new(Expr::desugar_block(vec![
                Stmt::VarDecl {
                    marks: Default::default(),
                    anonymous: false,
                    name: tmp_name,
                    expr: lhs,
                    type_constraint: None,
                    is_state: false,
                    is_our: false,
                    is_dynamic: false,
                    is_export: false,
                    export_tags: Vec::new(),
                    custom_traits: Vec::new(),
                    has_initializer: false,
                    constant: None,
                    bind: None,
                    where_constraint: None,
                },
                Stmt::Expr(Expr::Call {
                    name: Symbol::intern("defined"),
                    args: vec![tmp_var.clone()],
                    listop: false,
                }),
            ])),
            then_expr: Box::new(tmp_var),
            else_expr: Box::new(rhs),
        }
    } else if matches!(op, CompoundAssignOp::Andthen | CompoundAssignOp::Notandthen) {
        // andthen=: assign RHS only when LHS is defined, else keep LHS.
        // notandthen=: the inverse -- assign RHS only when LHS is UNdefined.
        let tmp_name = format!(
            "__mutsu_compound_lhs_{}",
            TMP_INDEX_COUNTER.fetch_add(1, Ordering::Relaxed)
        );
        let tmp_var = Expr::Var(tmp_name.clone());
        let (then_branch, else_branch) = if matches!(op, CompoundAssignOp::Andthen) {
            (rhs, tmp_var.clone())
        } else {
            (tmp_var.clone(), rhs)
        };
        Expr::Ternary {
            cond: Box::new(Expr::desugar_block(vec![
                Stmt::VarDecl {
                    marks: Default::default(),
                    anonymous: false,
                    name: tmp_name,
                    expr: lhs,
                    type_constraint: None,
                    is_state: false,
                    is_our: false,
                    is_dynamic: false,
                    is_export: false,
                    export_tags: Vec::new(),
                    custom_traits: Vec::new(),
                    has_initializer: false,
                    constant: None,
                    bind: None,
                    where_constraint: None,
                },
                Stmt::Expr(Expr::Call {
                    name: Symbol::intern("defined"),
                    args: vec![tmp_var],
                    listop: false,
                }),
            ])),
            then_expr: Box::new(then_branch),
            else_expr: Box::new(else_branch),
        }
    } else if matches!(op, CompoundAssignOp::Comma) {
        // `@a ,= X` has list precedence and desugars to `@a = @a, X`. The whole
        // RHS becomes a SINGLE element, so `@a` becomes `[@a_old, X]` — a
        // self-reference in `[0]`, NOT a flattening append. An `ArrayLiteral`
        // (rather than a `,`-`Binary`, which flattens both operands into a flat
        // list) matches the direct `@a = @a, (...)` structure.
        Expr::ArrayLiteral(vec![autoviv_compound_lhs(lhs, op), rhs])
    } else if let Some(user_op_name) = compound_assign_user_infix_name(op)
        && crate::parser::is_user_declared_sub(&user_op_name)
    {
        // A user-declared `infix:<OP=>` sub overrides the compound-assignment
        // operator directly (distinct from overriding the base `infix:<OP>`,
        // e.g. `multi sub infix:<+=> ($a is rw, $b) { $a -= $b }` — roast
        // S06-operator-overloading/infix.t). `$x OP= rhs` desugars to a plain
        // `Binary` at parse time (see the `else` arm below) with no trace of
        // the original `OP=` spelling left for the compiler to dispatch on, so
        // the override must be recognized here, while parsing still knows
        // this was compound-assignment syntax.
        // No METAOP_ASSIGN identity seeding here: a user `infix:<OP=>` replaces
        // the metaop wholesale, so it receives the container as-is — an
        // undefined `$x` reaches the sub's `is rw` parameter untouched
        // (verified against rakudo).
        // The node says that the declaration was seen here: by name alone the
        // compiler could take the call for the operator derived from
        // `infix:<OP>` and expand it into this very call again.
        Expr::UserRoutineCall {
            name: Symbol::intern(&user_op_name),
            args: vec![lhs, rhs],
            listop: false,
        }
    } else {
        Expr::Binary {
            left: Box::new(autoviv_compound_lhs(lhs, op)),
            op: op.token_kind(),
            right: Box::new(rhs),
            form: Default::default(),
        }
    }
}

/// The `infix:<OP=>` sub name a user could declare to override `lhs OP= rhs`
/// directly, or `None` for compound-assign forms with no corresponding
/// simple infix spelling (list/flow ops like `,=`, `//=`, `||=`, junctions).
fn compound_assign_user_infix_name(op: CompoundAssignOp) -> Option<String> {
    match op {
        CompoundAssignOp::Comma
        | CompoundAssignOp::DefinedOr
        | CompoundAssignOp::LogicalOr
        | CompoundAssignOp::LogicalAnd
        | CompoundAssignOp::KeywordOr
        | CompoundAssignOp::KeywordAnd
        | CompoundAssignOp::KeywordXor
        | CompoundAssignOp::Orelse
        | CompoundAssignOp::Andthen
        | CompoundAssignOp::Notandthen
        | CompoundAssignOp::JuncAny
        | CompoundAssignOp::JuncAll
        | CompoundAssignOp::JuncOne => None,
        other => Some(format!("infix:<{}>", other.symbol())),
    }
}

pub const COMPOUND_ASSIGN_OPS: &[CompoundAssignOp] = &[
    CompoundAssignOp::Comma,
    CompoundAssignOp::DefinedOr,
    CompoundAssignOp::LogicalOr,
    CompoundAssignOp::LogicalAnd,
    CompoundAssignOp::XorXor, // ^^= before ^=
    CompoundAssignOp::Power,  // **= before *= to match longest first
    CompoundAssignOp::Add,
    CompoundAssignOp::Sub,
    // String bitwise ops before ~= to match longest first
    CompoundAssignOp::StrBitAnd,     // ~&=
    CompoundAssignOp::StrBitOr,      // ~|=
    CompoundAssignOp::StrBitXor,     // ~^=
    CompoundAssignOp::StrShiftLeft,  // ~<=
    CompoundAssignOp::StrShiftRight, // ~>=
    CompoundAssignOp::Concat,
    CompoundAssignOp::Mul,
    CompoundAssignOp::Div,
    CompoundAssignOp::Mod,
    CompoundAssignOp::ListRepeat, // xx= before x= to match longest first
    CompoundAssignOp::Repeat,
    CompoundAssignOp::BitOr,
    CompoundAssignOp::BitAnd,
    CompoundAssignOp::BitXor,
    CompoundAssignOp::BitShiftLeft,  // +<=
    CompoundAssignOp::BitShiftRight, // +>=
    // Boolean bitwise ops
    CompoundAssignOp::BoolBitAnd, // ?&=
    CompoundAssignOp::BoolBitOr,  // ?|=
    CompoundAssignOp::BoolBitXor, // ?^=
    // Junction compound assignment: |=, &=, ^= -- must come after all prefixed variants
    CompoundAssignOp::JuncAny,    // |=
    CompoundAssignOp::JuncAll,    // &=
    CompoundAssignOp::JuncOne,    // ^=
    CompoundAssignOp::Min,        // min=
    CompoundAssignOp::Max,        // max=
    CompoundAssignOp::Orelse,     // orelse= before or= to match longest first
    CompoundAssignOp::KeywordOr,  // or=
    CompoundAssignOp::Notandthen, // notandthen= before andthen=/and= to match longest first
    CompoundAssignOp::Andthen,    // andthen= before and= to match longest first
    CompoundAssignOp::KeywordAnd, // and=
    CompoundAssignOp::KeywordXor, // xor=
    CompoundAssignOp::IntDiv,     // div=
    CompoundAssignOp::Lcm,        // lcm=
    CompoundAssignOp::Gcd,        // gcd=
];

pub fn compound_assign_op_from_name(op: &str) -> Option<CompoundAssignOp> {
    COMPOUND_ASSIGN_OPS.iter().copied().find(|candidate| {
        candidate
            .symbol()
            .strip_suffix('=')
            .unwrap_or(candidate.symbol())
            == op
    })
}
