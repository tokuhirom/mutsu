//! Expression-statement parsing: facade re-exporting themed submodules.
mod block_arg_call;
mod core;
mod let_temp;
pub mod lvalue;
pub mod predicates;

pub(in crate::parser) use block_arg_call::bareword_block_call_expr;
pub(super) use core::expr_stmt;
pub(in crate::parser) use core::infix_follows_call;
pub(super) use let_temp::{let_stmt, temp_stmt};
