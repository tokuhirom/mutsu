//! An assignment operator named as a routine: `infix:<+=>($x, 5)`, `&[~=]`.
//!
//! Rakudo derives the routine from the operator under the `=`, with a first
//! operand it writes to. It is compiled as the block that says so,
//! `-> \\target, \\source { target += source }`: the raw parameters hand the
//! assignment the caller's own container, whether a variable, an element or an
//! element that does not exist yet.

use super::Compiler;
use crate::ast::{Expr, ParamDef, Stmt};
use crate::rakuast::compound::expansion::{
    build_compound_assign_expr, build_custom_compound_assign_expr,
};
use crate::rakuast::compound::op::CompoundAssignOp;
use crate::token_kind::TokenKind;

const TARGET: &str = "__mutsu_assign_op_target";
const SOURCE: &str = "__mutsu_assign_op_source";

/// The operator of the routine name `name` (`+=` of `infix:<+=>`).
// Cost: O(k), k = length of `name`.
fn infix_symbol(name: &str) -> Option<&str> {
    let quoted = name.strip_prefix("infix:")?;
    match quoted.strip_prefix('<') {
        Some(rest) => rest.strip_suffix('>'),
        None => quoted.strip_prefix('«')?.strip_suffix('»'),
    }
}

/// The operator under the `=` of the routine name `name` (`+` of
/// `infix:<+=>`), when it is an assignment operator.
// Cost: O(k), k = length of `name`.
fn assigned_operator(name: &str) -> Option<&str> {
    crate::rakuast::hyper_assign::assignment_metaop_base(infix_symbol(name)?)
}

/// `base` without its reversing `R`s, and whether they swap the operands.
// Cost: O(k), k = length of `base`.
fn unreversed(base: &str) -> (&str, bool) {
    let forward = base.trim_start_matches('R');
    if forward.is_empty() {
        return (base, false);
    }
    (forward, (base.len() - forward.len()) % 2 == 1)
}

/// Whether a declaration of `name` replaces a derived assignment operator, or
/// the Unicode operator one is derived from.
// Cost: O(k), k = length of `name`.
pub fn replaces_assign_operator(name: &str) -> bool {
    let name = name.trim_start_matches('&');
    assigned_operator(name).is_some()
        || UNICODE_OPERATORS
            .iter()
            .any(|(_, _, routine)| *routine == name)
}

/// The Unicode spelling of an operator, the operator it is, and its routine.
const UNICODE_OPERATORS: [(&str, &str, &str); 3] = [
    ("×", "*", "infix:<×>"),
    ("÷", "/", "infix:<÷>"),
    ("−", "-", "infix:<−>"),
];

impl Compiler {
    /// `infix:<+=>($x, 5)` over a variable is the assignment `$x += 5`.
    // Cost: O(k), k = length of `name`, for any other name.
    pub(super) fn assign_operator_call(&self, name: &str, args: &[Expr]) -> Option<Expr> {
        let block = self.assign_operator_block(name)?;
        if let [
            target @ (Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_)),
            source,
        ] = args
            && !matches!(source, Expr::Unary { .. })
            && !matches!(source, Expr::Binary { op, .. } if *op == TokenKind::FatArrow)
            && let Some(op) = assigned_operator(name)
                .and_then(|op| CompoundAssignOp::from_op_name(self.ascii_operator(op)))
        {
            return build_compound_assign_expr(target.clone(), op, source.clone()).ok();
        }
        Some(Expr::CallOn {
            target: Box::new(block),
            args: args.to_vec(),
        })
    }

    /// `*` for `×`, `/` for `÷` and `-` for `−`, unless the program has an
    /// operator of that name of its own.
    // Cost: O(1).
    fn ascii_operator<'n>(&self, op: &'n str) -> &'n str {
        let Some((_, ascii, routine)) = UNICODE_OPERATORS.iter().find(|(name, ..)| *name == op)
        else {
            return op;
        };
        let own = !self.fold_ctx.derives_assign_operator(routine)
            || super::compile_inputs::is_imported_function(routine);
        if own { op } else { ascii }
    }

    /// The operator under the `=` of `name`, when `name` is an assignment
    /// operator the program neither declares nor imports.
    // Cost: O(k), k = length of `name`, for any other name.
    pub(super) fn derived_assign_operator<'n>(&self, name: &'n str) -> Option<&'n str> {
        let base = self.ascii_operator(assigned_operator(name)?);
        // `infix:<⚛+=>` is a core routine; there is no `infix:<⚛+>`.
        let written = infix_symbol(name);
        if written.is_some_and(mutsu_syntax::core_infix_names::rakudo_declares_infix) {
            return None;
        }
        let forward = unreversed(base).0;
        if CompoundAssignOp::from_op_name(forward).is_none()
            && !mutsu_syntax::core_infix_names::rakudo_declares_infix(forward)
            // `infix:<xy=>` of a declared `infix:<xy>`.
            && !self.fold_ctx.saw_operator_decl()
        {
            return None;
        }
        let derived = self.fold_ctx.derives_assign_operator(name)
            && !super::compile_inputs::is_imported_function(name);
        derived.then_some(base)
    }

    /// The block that is the assignment operator routine `name`, unless the
    /// program declares or imports a routine of that name.
    // Cost: O(k), k = length of `name`, for any other name.
    pub(super) fn assign_operator_block(&self, name: &str) -> Option<Expr> {
        let op = self.derived_assign_operator(name)?;
        let param = |name: &str| {
            let mut param = ParamDef::blank(name.to_string());
            param.sigilless = true;
            param.block_param = true;
            param
        };
        // `R+=` assigns to its second operand.
        let (op, reversed) = unreversed(op);
        let (written, read) = if reversed {
            (SOURCE, TARGET)
        } else {
            (TARGET, SOURCE)
        };
        let target = Expr::BareWord(written.to_string());
        let source = Expr::BareWord(read.to_string());
        let assignment = if let Some(op) = CompoundAssignOp::from_op_name(op) {
            build_compound_assign_expr(target, op, source).ok()?
        } else {
            build_custom_compound_assign_expr(target, op.to_string(), source).ok()?
        };
        Some(Expr::AnonSubParams {
            params: vec![TARGET.to_string(), SOURCE.to_string()],
            param_defs: vec![param(TARGET), param(SOURCE)],
            return_type: None,
            body: vec![Stmt::Expr(assignment)],
            is_rw: false,
            is_raw: false,
            custom_traits: Default::default(),
            is_whatever_code: false,
            declarator: crate::ast::RoutineDeclarator::PointyBlock,
        })
    }
}
