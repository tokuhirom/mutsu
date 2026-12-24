//! An assignment operator named as a routine: `infix:<+=>($x, 5)`, `&[~=]`.
//!
//! Rakudo derives the routine from the operator under the `=`, with a first
//! operand it writes to. It is compiled as the block that says so,
//! `-> \\target, \\source { target += source }`: the raw parameters hand the
//! assignment the caller's own container, whether a variable, an element or an
//! element that does not exist yet.

use super::Compiler;
use crate::ast::{Expr, ParamDef, Stmt};
use crate::rakuast::compound::expansion::build_compound_assign_expr;
use crate::rakuast::compound::op::CompoundAssignOp;
use crate::token_kind::TokenKind;

const TARGET: &str = "__mutsu_assign_op_target";
const SOURCE: &str = "__mutsu_assign_op_source";

/// The operator under the `=` of the routine name `name` (`+` of
/// `infix:<+=>`), when it is an assignment operator.
// Cost: O(k), k = length of `name`.
fn assigned_operator(name: &str) -> Option<&str> {
    let op = name
        .strip_prefix("infix:")
        .and_then(|quoted| match quoted.strip_prefix('<') {
            Some(rest) => rest.strip_suffix('>'),
            None => quoted.strip_prefix('«')?.strip_suffix('»'),
        })?;
    crate::rakuast::hyper_assign::assignment_metaop_base(op)
}

/// Whether a declaration of `name` replaces a derived assignment operator.
// Cost: O(k), k = length of `name`.
pub fn declares_assign_operator(name: &str) -> bool {
    assigned_operator(name.trim_start_matches('&')).is_some()
}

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
            && let Some(op) = assigned_operator(name).and_then(CompoundAssignOp::from_op_name)
        {
            return build_compound_assign_expr(target.clone(), op, source.clone()).ok();
        }
        Some(Expr::CallOn {
            target: Box::new(block),
            args: args.to_vec(),
        })
    }

    /// The operator under the `=` of `name`, when `name` is an assignment
    /// operator the program neither declares nor imports.
    // Cost: O(k), k = length of `name`, for any other name.
    pub(super) fn derived_assign_operator<'n>(&self, name: &'n str) -> Option<&'n str> {
        let base = assigned_operator(name)?;
        CompoundAssignOp::from_op_name(base)?;
        let derived = self.fold_ctx.derives_assign_operator(name)
            && !super::compile_inputs::is_imported_function(name);
        derived.then_some(base)
    }

    /// The block that is the assignment operator routine `name`, unless the
    /// program declares or imports a routine of that name.
    // Cost: O(k), k = length of `name`, for any other name.
    pub(super) fn assign_operator_block(&self, name: &str) -> Option<Expr> {
        let op = CompoundAssignOp::from_op_name(self.derived_assign_operator(name)?)?;
        let param = |name: &str| {
            let mut param = ParamDef::blank(name.to_string());
            param.sigilless = true;
            param.block_param = true;
            param
        };
        let assignment = build_compound_assign_expr(
            Expr::BareWord(TARGET.to_string()),
            op,
            Expr::BareWord(SOURCE.to_string()),
        )
        .ok()?;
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
