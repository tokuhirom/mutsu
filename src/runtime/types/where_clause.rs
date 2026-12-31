//! Asking a parameter's `where` clause about the value it is to bind.
//!
//! Every binder path (positional, named, slurpy, capture) and the frames that
//! run a clause as a prologue ask it here.

use super::*;
use crate::param_code::ParamChunks;

/// How a clause that is a method call on the topic (`where .so`) answers.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(in crate::runtime) enum TopicCall {
    /// By the truth of its result, like a block.
    Truth,
    /// By a smartmatch against its result, like any other expression.
    Smartmatch,
}

impl Interpreter {
    /// Whether `value` satisfies the `where` clause of `pd`, asked with `$_`
    /// and the clause's placeholders bound to it. A clause that throws
    /// propagates its exception (Net::Netmask's `dec2ip` dies with its own
    /// message); the topic is given back on that path too.
    ///
    /// `record_free_var_writes` is that of [`Self::eval_param_where_value`]:
    /// a clause may assign a captured lexical of the caller, and the write is
    /// recorded for the caller's slot by the clause's compile-time
    /// `free_var_writes`. (Comparing `env` around the clause instead was
    /// unsound: `Env::iter` walks only the innermost overlay.)
    // Cost: O(1) beyond running the clause.
    pub(in crate::runtime) fn where_clause_holds(
        &mut self,
        pd: &ParamDef,
        where_expr: &Expr,
        value: &Value,
        record_free_var_writes: bool,
        topic_call: TopicCall,
    ) -> Result<bool, RuntimeError> {
        let topic = crate::symbol::wk::topic();
        let saved_topic = self.env.get_sym(topic).cloned();
        self.env.insert_sym(topic, value.clone());
        let by_truth = match where_expr {
            Expr::AnonSub { .. } => true,
            Expr::MethodCall { target, .. } => {
                topic_call == TopicCall::Truth
                    && matches!(target.as_ref(), Expr::Var(name) if name == "_")
            }
            _ => false,
        };
        let placeholders = self
            .param_chunks(pd)
            .map_or(&[][..], |chunks| &chunks.where_placeholders);
        for name in placeholders {
            self.env.insert(name.clone(), value.clone());
            // A `where` block's parameter is read-only, so
            // `where { $^x = ... }` dies.
            self.lexicals.mark_readonly(name);
        }
        let answer = self
            .eval_param_where_value(pd, record_free_var_writes)
            .and_then(|answer| match by_truth {
                true => self.eval_truthy_result(&answer),
                false => self.vm_try_smart_match(value, &answer),
            });
        for name in placeholders {
            self.lexicals.unmark_readonly(name);
            self.env.remove(name);
        }
        match saved_topic {
            Some(previous) => {
                self.env.insert_sym(topic, previous);
            }
            None => {
                self.env.remove_sym(topic);
            }
        }
        answer
    }

    /// [`Self::where_clause_holds`] for a parameter that is not bound yet: a
    /// clause that names it (`$x where { $x > 0 }`) reads the value too.
    // Cost: O(1) beyond running the clause.
    pub(in crate::runtime) fn where_clause_holds_unbound(
        &mut self,
        pd: &ParamDef,
        where_expr: &Expr,
        (binding_name, name_sym): (&str, Symbol),
        value: &Value,
        record_free_var_writes: bool,
    ) -> Result<bool, RuntimeError> {
        let names_it = !pd.name.is_empty()
            && self
                .param_chunks(pd)
                .is_none_or(|chunks: &ParamChunks| chunks.where_may_read_param);
        if !names_it {
            return self.where_clause_holds(
                pd,
                where_expr,
                value,
                record_free_var_writes,
                TopicCall::Truth,
            );
        }
        let saved = self.env.get_sym(name_sym).cloned();
        self.bind_param_value_sym(binding_name, name_sym, value.clone());
        let answer = self.where_clause_holds(
            pd,
            where_expr,
            value,
            record_free_var_writes,
            TopicCall::Truth,
        );
        match saved {
            Some(previous) => {
                self.env.insert_sym(name_sym, previous);
            }
            None => {
                self.env.remove_sym(name_sym);
            }
        }
        answer
    }
}
