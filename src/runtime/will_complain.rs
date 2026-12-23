//! `will complain BLOCK` (`use experimental :will-complain`, #23262): the
//! block, called with the value that failed the check, gives what the message
//! of an `X::TypeCheck::*` says in place of `expected … but got …`.
//!
//! - A type's block (`subset S will complain { … }`) is filed under the type's
//!   name in the registry; a subset of it does not inherit it, and neither
//!   does `S:D`.
//! - An attribute's is filed there under its class and name.
//! - A variable's is scoped with the variable, in the env
//!   ([`MetaNs::VarComplaint`]).
//! - A parameter's stays on its `ParamDef` and runs in the callee's frame.
//!
//! The `X::TypeCheck::*` builders of the interpreter ask here
//! ([`Interpreter::with_complaint`]); one check of a process-wide flag is all
//! that a program without a complaint pays, and only when a check fails.

use super::*;
use crate::meta_ns::MetaNs;
use std::sync::atomic::{AtomicBool, Ordering};

/// Process-global, monotonic: set by the first `will complain` declaration
/// that runs on any interpreter.
static COMPLAINT_SEEN: AtomicBool = AtomicBool::new(false);

// Cost: O(1).
#[inline]
fn complaint_possible() -> bool {
    COMPLAINT_SEEN.load(Ordering::Relaxed)
}

/// The key a variable's complaint is filed under in the env, from the name as
/// a message spells it (`$x`, `@a`) or as the compiler does (`x`, `@a`).
// Cost: O(|name|).
fn var_key(name: &str) -> Symbol {
    MetaNs::VarComplaint.key_for_str(name.strip_prefix('$').unwrap_or(name))
}

impl Interpreter {
    /// File `block` as the complaint of the type `name`.
    // Cost: O(|name|).
    pub(crate) fn declare_type_complaint(&mut self, name: Symbol, block: Value) {
        COMPLAINT_SEEN.store(true, Ordering::Relaxed);
        self.types
            .registry_mut()
            .type_complaints
            .insert(name.resolve().to_string(), block);
    }

    /// File `block` as the complaint of the attribute `attr` of `class`.
    // Cost: O(|class| + |attr|).
    pub(crate) fn declare_attribute_complaint(&mut self, class: &str, attr: &str, block: Value) {
        COMPLAINT_SEEN.store(true, Ordering::Relaxed);
        self.types
            .registry_mut()
            .attribute_complaints
            .insert((class.to_string(), attr.to_string()), block);
    }

    /// File `block` as the complaint of the variable `name` declared here.
    // Cost: O(d), d = env tiers walked.
    pub(crate) fn declare_var_complaint(&mut self, name: &str, block: Value) {
        COMPLAINT_SEEN.store(true, Ordering::Relaxed);
        // A plain declaration of the same name has to reach
        // `shadow_var_complaint`, which the fast declaration lanes skip while
        // no variable has scoped metadata of this kind.
        crate::runtime::var_dynamic_scope::note_scoped_var_meta();
        let key = var_key(name);
        self.journal_body_shadowed_meta(key);
        self.env.insert_sym(key, block);
    }

    /// A declaration of `name` without a complaint: it hides the one of an
    /// enclosing declaration of the same name.
    // Cost: O(d), d = env tiers walked; O(1) while no complaint exists.
    pub(crate) fn shadow_var_complaint(&mut self, name: &str) {
        if !complaint_possible() {
            return;
        }
        let key = var_key(name);
        if self.env.get_sym(key).is_some_and(|v| !v.is_nil()) {
            self.journal_body_shadowed_meta(key);
            self.env.insert_sym(key, Value::NIL);
        }
    }

    /// `err`, a failed type check, with the message its variable's, attribute's
    /// or type's complaint gives; `err` itself when none is declared.
    // Cost: O(1) while no complaint exists; else O(d + m), d = env tiers, m =
    // message length, plus the block's run.
    pub(crate) fn with_complaint(&mut self, err: RuntimeError) -> RuntimeError {
        if !complaint_possible() {
            return err;
        }
        let Some(check) = FailedCheck::of(&err) else {
            return err;
        };
        let block = check
            .symbol
            .as_deref()
            .and_then(|symbol| self.symbol_complaint(symbol))
            .or_else(|| self.type_complaint(&check.expected));
        match block {
            Some(block) => self.complain(err, block, check.got),
            None => err,
        }
    }

    /// [`Self::with_complaint`] for a store into the attribute `attr` of an
    /// object of `class`, by code that may belong to no method of the class.
    // Cost: as `with_complaint`, plus O(c), c = classes in the MRO.
    pub(crate) fn with_attribute_complaint(
        &mut self,
        class: &str,
        attr: &str,
        err: RuntimeError,
    ) -> RuntimeError {
        if !complaint_possible() {
            return err;
        }
        let (Some(check), Some(block)) = (
            FailedCheck::of(&err),
            self.attribute_complaint(class, attr),
        ) else {
            return err;
        };
        self.complain(err, block, check.got)
    }

    /// `err`, raised while binding `params`, with the message the complaint of
    /// the parameter it names gives.
    // Cost: O(1) while no parameter has a complaint; else O(p + t), p =
    // parameters, t = their traits, plus the block's run.
    pub(crate) fn with_parameter_complaint(
        &mut self,
        params: &[crate::ast::ParamDef],
        err: RuntimeError,
    ) -> RuntimeError {
        if params.iter().all(|p| p.trait_args.is_empty()) {
            return err;
        }
        let Some(check) = FailedCheck::of(&err) else {
            return err;
        };
        let block = params
            .iter()
            .find(|p| {
                check.symbol.as_deref()
                    == Some(crate::runtime::types::param_display_name(p).as_str())
            })
            .and_then(|p| crate::ast::will_complain::block_of_args(&p.trait_args));
        let Some(block) = block else {
            return err;
        };
        let body = [Stmt::Expr(block.clone())];
        match self.vm_eval_block_value(&body) {
            Ok(block) => self.complain(err, block, check.got),
            Err(_) => err,
        }
    }

    /// The complaint of the variable or attribute a message calls `symbol`.
    // Cost: O(d), d = env tiers walked, or as `attribute_complaint`.
    fn symbol_complaint(&mut self, symbol: &str) -> Option<Value> {
        if let Some(attr) = symbol
            .strip_prefix(['$', '@', '%', '&'])
            .and_then(|s| s.strip_prefix('!'))
            .filter(|attr| !attr.is_empty())
        {
            let class = self.current_package();
            return self.attribute_complaint(&class, attr);
        }
        self.env
            .get_sym(var_key(symbol))
            .filter(|v| !v.is_nil())
            .cloned()
    }

    // Cost: O(c), c = classes in the MRO of `class`.
    fn attribute_complaint(&mut self, class: &str, attr: &str) -> Option<Value> {
        let mro = self.types.registry_mut().class_mro(class);
        let registry = self.types.registry();
        mro.iter().find_map(|c| {
            registry
                .attribute_complaints
                .get(&(c.resolve().to_string(), attr.to_string()))
                .cloned()
        })
    }

    // Cost: O(|name|).
    fn type_complaint(&self, expected: &Value) -> Option<Value> {
        let ValueView::Package(name) = expected.view() else {
            return None;
        };
        let name = self.lexical_env_remap_name(&name.resolve());
        self.types.registry().type_complaints.get(&name).cloned()
    }

    /// `err` with what `block` says of `got` behind the head of its message. A
    /// block that dies or gives no `Str` leaves the exception without a
    /// message, as in rakudo.
    // Cost: O(m), m = message length, plus the block's run.
    fn complain(&mut self, mut err: RuntimeError, block: Value, got: Value) -> RuntimeError {
        let said = self
            .call_sub_value(block, vec![got])
            .ok()
            .filter(|said| matches!(said.view(), ValueView::Str(_)));
        let class = err
            .exception
            .as_ref()
            .map(|e| crate::value::what_type_name(e))
            .unwrap_or_default();
        let message = match said {
            Some(said) => {
                let head = err.message.split_once("; ").map_or("", |(head, _)| head);
                let said = crate::word_wrap::naive_word_wrap(&said.to_string_value(), 72);
                format!("{head}; {said}")
            }
            None => format!("Died with {class}"),
        };
        if let Some(exception) = &err.exception
            && let ValueView::Instance { attributes, .. } = exception.view()
        {
            attributes.insert("message".to_string(), Value::str(message.clone()));
        }
        err.message = message.into();
        err
    }
}

/// What a failed type check says of itself.
struct FailedCheck {
    /// The variable, attribute or parameter, as the message spells it.
    symbol: Option<String>,
    expected: Value,
    got: Value,
}

impl FailedCheck {
    // Cost: O(1).
    fn of(err: &RuntimeError) -> Option<Self> {
        let ValueView::Instance { attributes, .. } = err.exception.as_ref()?.view() else {
            return None;
        };
        let attrs = attributes.as_map();
        Some(Self {
            symbol: attrs
                .get("symbol")
                .or_else(|| attrs.get("parameter"))
                .map(Value::to_string_value),
            expected: attrs.get("expected")?.clone(),
            got: attrs.get("got")?.clone(),
        })
    }
}
