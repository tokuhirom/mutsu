//! `&?ROUTINE`: the routine lexically enclosing the code that reads it.
//!
//! A block or pointy block is not a routine boundary, so `&?ROUTINE` inside one
//! means the routine the block was WRITTEN in. A closure that reads it carries
//! that routine from its creation (`build_closure` binds it into the closure's
//! own captured env), so it still means the same routine when it runs after the
//! routine returned (a lazy `map`) or from another routine. Only code with no
//! such binding (a block run on a path that never went through `build_closure`)
//! falls back to the routine currently on the stack.

use super::*;

impl Interpreter {
    /// The env key a closure carries its creator's enclosing routine under.
    pub(crate) const CAPTURED_ROUTINE_KEY: &'static str = "&?ROUTINE";

    /// The value of `&?ROUTINE` at this point of execution; `Nil` outside a routine.
    // Cost: O(d), d = pointy-block frames above the enclosing routine on the routine stack.
    pub(crate) fn enclosing_routine_value(&self) -> Value {
        // A running closure answers from the binding it was created with.
        if self
            .routine_stack
            .last()
            .is_some_and(|frame| frame.name == crate::sym!("<pointy-block>"))
            && let Some(top) = self.block_stack_top()
            && let ValueView::Sub(data) = top.view()
            && let Some(bound) = data.env.get(Self::CAPTURED_ROUTINE_KEY)
        {
            return bound.clone();
        }
        // Skip pointy-block entries to find the enclosing routine
        let entry = self
            .routine_stack
            .iter()
            .rev()
            .find(|frame| frame.name != crate::sym!("<pointy-block>"));
        if let Some(frame) = entry {
            // Anonymous subs are pushed with "<anon>" as the sentinel name.
            // Return the block_stack Sub directly so callers can invoke it.
            if frame.name.is_empty() || frame.name == crate::sym!("<anon>") {
                if let Some(val) = self.block_stack_top()
                    && matches!(val.view(), ValueView::Sub(_))
                {
                    return val;
                }
                return Value::NIL;
            }
            // A method's is the class's own method object, whose call takes
            // the invocant first.
            if (frame.is_method || frame.is_submethod)
                && let Some(method) = self.running_method_object(frame.package, frame.name)
            {
                return method;
            }
            if frame.is_submethod {
                let mut env = crate::env::Env::new();
                env.insert(
                    "__mutsu_callable_type".to_string(),
                    Value::str_from("Submethod"),
                );
                env.insert(
                    "__mutsu_routine_name".to_string(),
                    Value::str(
                        crate::qualified::qualified(frame.package, frame.name)
                            .as_str()
                            .to_string(),
                    ),
                );
                return Value::make_sub(
                    frame.package,
                    frame.name,
                    Vec::new(),
                    Vec::new(),
                    Vec::new(),
                    false,
                    env,
                );
            }
            // A named sub's `&?ROUTINE` is the routine `&name` denotes, the
            // same object (`&?ROUTINE === &f`), not a fresh by-name stub.
            if !frame.is_method && !crate::qualified::is_qualified(frame.name) {
                let by_name = self.resolve_code_var_scoped(frame.name.as_str(), super::accessors_resolve::CodeVarEnv::All);
                if let ValueView::Sub(data) = by_name.view() {
                    // In a candidate of a `multi` it is that candidate.
                    let candidate = Self::candidate_running(&data, frame.code);
                    return candidate.unwrap_or(by_name);
                }
            }
            return Value::routine_parts(frame.package, frame.name, false);
        }
        Value::NIL
    }

    /// The candidate of the dispatcher `family` whose body is the code at
    /// `code`; `None` when `family` is no dispatcher or its `proto` runs.
    // Cost: O(c), c = the family's candidates.
    fn candidate_running(family: &crate::value::SubData, code: usize) -> Option<Value> {
        let candidates = family.env.get("__mutsu_multi_dispatch_candidates")?;
        let ValueView::Array(items, _) = candidates.view() else {
            return None;
        };
        items
            .iter()
            .find(|candidate| {
                matches!(candidate.view(), ValueView::Sub(data)
                    if data.compiled_routine.as_ref().is_some_and(|cf| Arc::as_ptr(&cf.code) as usize == code))
            })
            .map(|candidate| match candidate.view() {
                ValueView::Sub(data) => {
                    let mut marked = (**data).clone();
                    marked
                        .env
                        .insert("__mutsu_is_multi_candidate".to_string(), Value::TRUE);
                    Value::sub_value(crate::gc::Gc::new(marked))
                }
                _ => candidate.clone(),
            })
    }

    /// The method object of the method `name` of `owner` that is running: the
    /// `only` method, the candidate of a `multi` whose body the current code
    /// is, or the dispatcher while its `proto` runs. `None` when `owner`
    /// declares no such method.
    // Cost: O(c + p) to build a method's object, c = `owner`'s candidates, p =
    // the method's parameters; a dispatcher's builds all its candidates.
    fn running_method_object(&self, owner: Symbol, name: Symbol) -> Option<Value> {
        // A private method's frame carries the `!` of its call.
        let name = name.as_str().strip_prefix('!').map_or(name, Symbol::intern);
        let registry = self.types.registry();
        let defs = registry.user_methods(owner, name).unwrap_or_default();
        let has_proto = registry.method_entry_proto_sym(owner, name).is_some();
        let running = defs.iter().position(|def| {
            def.compiled_code
                .as_ref()
                .is_some_and(|cc| Arc::as_ptr(cc) as usize == self.current_code)
        });
        // Code the method runs beside its body (a parameter default) is not
        // the body's: a sole method is still the one.
        let idx = running.or((defs.len() == 1 && !has_proto).then_some(0));
        let Some(idx) = idx else {
            let first = defs.first().filter(|_| has_proto).cloned()?;
            drop(registry);
            let family = self.classhow_lookup_all_candidates(owner.as_str(), name.as_str(), owner);
            return Some(self.make_method_object_with_owner_ex(
                name.as_str(),
                &first,
                true,
                first.return_type.clone(),
                None,
                Some(owner.as_str()),
                false,
                Some(family),
                0,
            ));
        };
        let def = defs[idx].clone();
        drop(registry);
        let return_type = def.return_type.clone();
        Some(self.make_method_object_with_owner_ex(
            name.as_str(),
            &def,
            false,
            return_type,
            None,
            Some(owner.as_str()),
            def.is_multi,
            None,
            idx,
        ))
    }
}
