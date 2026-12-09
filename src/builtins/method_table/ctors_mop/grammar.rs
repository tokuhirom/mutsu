//! `Grammar.parse`, `.subparse` and `.parsefile` (ADR-11276 slice 4, §9.46).
//!
//! Rakudo declares the three on `Grammar` itself, so a user grammar's own
//! `method parse` that defers with `nextsame`/`callwith` reaches them as the
//! last candidate of its MRO. A grammar value has no row shape, so each row is
//! reached through its owner by [`crate::builtins::method_table::invoke_owner_raw`],
//! the receiver first among the arguments, and answers with the one
//! implementation the direct `G.parse(...)` call uses
//! (`Interpreter::dispatch_package_parse`). The start rule runs on `self.new`,
//! so a grammar's own `new` runs once per parse (#13731).

use crate::builtins::method_table::{Handler, MethodRow, RowFlags};
use crate::runtime::{GrammarParse, Interpreter};
use crate::value::{RuntimeError, Value};

macro_rules! row {
    ($op:ident) => {
        MethodRow {
            owner: "Grammar",
            name: GrammarParse::$op.name(),
            arity: 2,
            handler: Handler::Interp(|interp, target, args, _named| {
                grammar_parse(interp, target, GrammarParse::$op, args)
            }),
            // Besides `:rule`, `:args` and `:actions` (`:enc` of `parsefile`),
            // the methods hand `%_` to the cursor they start (`:pos`), so
            // every named argument is theirs.
            flags: RowFlags::OWNER_ONLY
                .or(RowFlags::SLURPY)
                .or(RowFlags::ANY_NAMED),
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[row!(Parse), row!(Parsefile), row!(Subparse)];

/// Run `method` on the grammar `target` (a type object or an instance). `args`
/// is the receiver followed by the call's own arguments, named ones included
/// as pairs; a receiver that is not a grammar declines.
// Cost: O(n + r + c), n = parsed text length, r = mixed roles,
// c = registered classes, plus role composition and the grammar's own rules.
fn grammar_parse(
    interp: &mut Interpreter,
    target: &Value,
    method: GrammarParse,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    let class_name = match interp.grammar_receiver_class(target) {
        Ok(Some(name)) => name,
        Ok(None) => return None,
        Err(error) => return Some(Err(error)),
    };
    // The text to parse is read through a Proxy argument (an `is mooish`
    // attribute: `Recipe.subparse($!recipe)`), not parsed as the Proxy's own
    // name.
    let mut call_args = Vec::with_capacity(args.len().saturating_sub(1));
    for arg in &args[1..] {
        if arg.is_proxy_value() {
            match interp.auto_fetch_proxy(arg) {
                Ok(value) => call_args.push(value),
                Err(error) => return Some(Err(error)),
            }
        } else {
            call_args.push(arg.clone());
        }
    }
    Some(interp.dispatch_package_parse_on(Some(target), &class_name, method, &call_args))
}
