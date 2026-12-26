//! A code object's `$!do`: its executable body, as `nqp::getattr` /
//! `nqp::bindattr` address it (#11207, ADR-11203).
//!
//! Rakudo keeps a routine's body in `Code.$!do`. Rebinding that attribute
//! replaces what every call of the routine runs, while the object's identity,
//! name, signature and mixins stay. Upstream NativeCall's backend-neutral path
//! relies on it:
//!
//! ```raku
//! my $do := nqp::getattr($replacement, Code, '$!do');
//! nqp::bindattr(self, Code, '$!do', $do);
//! ```
//!
//! mutsu already has one mechanism that makes every call path of a routine
//! (named call, `&f` value call, the name-keyed call caches, TRIR, the JIT)
//! run something other than its declared body: the `.wrap` chain. Rakudo's
//! `.wrap` is itself a `$!do` rebind, so a bound body is modelled as the
//! **innermost** entry of that chain, under the reserved handle
//! [`DO_BODY_HANDLE`]. Wrappers `.wrap`ped later still run around it, and
//! their `callsame` reaches it. The declared body is no longer reached, because
//! the bound body never defers to it.
//!
//! A `$!do` value is a direct code object: calling it runs that body without
//! entering any wrap chain (the `SubData::is_direct_code` flag `nextcallee`
//! also uses). Rakudo's `$!do` is a `ForeignCode`; mutsu's is the `Sub`/`Block`
//! itself, which is what callers do with it (call it, rename it, bind it).
//!
//! Rakudo's `Code.name` is `nqp::getcodename($!do)`: a routine and its body
//! share one name. A `$!do` copy therefore links back to the code object it
//! was copied from, and [`Interpreter::code_name_holder`] follows those links
//! (and a routine's bound body) to the one object whose name `.name` reports
//! and `set_name` / `nqp::setcodename` rewrite (#11462).

use crate::value::{FunctionDefHostExt};
use super::*;
use crate::gc::Gc;
use crate::value::SubData;

/// The wrap-chain handle id of a bound `$!do` body. `.wrap` handles count up
/// from 1, so 0 never names a user wrapper.
pub(crate) const DO_BODY_HANDLE: u64 = crate::value::routine_cell::DO_BODY_HANDLE;

/// The routine an nqp attribute op addresses as `$!do`, when it does: the
/// attribute name is `$!do` and `obj` is a code object (a `Sub`, or a `Sub`
/// with roles mixed in, such as `$r does NativeCall::Native[...]`).
// Cost: O(1).
pub(crate) fn code_do_target(obj: &Value, name: &str) -> Option<Gc<SubData>> {
    if name != "$!do" {
        return None;
    }
    match Interpreter::unwrap_callable_mixin(obj.clone()).view() {
        ValueView::Sub(data) => Some(data.clone()),
        _ => None,
    }
}

/// The env key under which a `$!do` copy records the code object it was
/// copied from. Rakudo's `Code.name` is `nqp::getcodename($!do)`, so a routine
/// and its `$!do` share one name: renaming either renames both. mutsu's `$!do`
/// is a distinct copy, so the copy points back at the object that owns the
/// name (#11462).
const DO_OWNER_KEY: &str = "__mutsu_do_owner";

/// How many `$!do` / owner links a name lookup follows. Each link points at an
/// object that existed before the one holding it, so the links cannot form a
/// cycle; the bound only keeps a pathological chain from running long.
const NAME_LINK_LIMIT: usize = 64;

/// The wrap-table name of routine `name` declared in `package`: the bare name
/// for a routine of GLOBAL, `Package::name` for one of a named package.
// Cost: O(n), n = bytes of the name.
pub(crate) fn wrap_ledger_name(package: Symbol, name: &str) -> String {
    if crate::qualified::is_global_package(package) || crate::qualified::is_qualified_str(name) {
        name.to_string()
    } else {
        crate::qualified::qualified_text(package, name).as_str().to_string()
    }
}

/// Whether `data` is a direct code object (runs without entering a wrap chain).
// Cost: O(1).
pub(crate) fn is_direct(data: &SubData) -> bool {
    data.is_direct_code
}

/// The code object a `$!do` copy was taken from (its name and wrap-chain
/// owner), or `None` for a code object that is not such a copy.
// Cost: O(1).
pub(crate) fn do_owner(data: &SubData) -> Option<Value> {
    if !is_direct(data) {
        return None;
    }
    data.env.get(DO_OWNER_KEY).cloned()
}

/// The `(class, method, candidate)` slot of a method code object -- one a
/// method trait handler or a `.^lookup(...).candidates[N]` holds -- whose
/// `$!do` is the body method dispatch runs (ADR-11827 §2.4). `None` for a
/// plain routine.
// Cost: O(1).
fn method_do_slot(data: &SubData) -> Option<(String, String, usize)> {
    let cls = data.env.get("__mutsu_lookup_class")?;
    let meth = data.env.get("__mutsu_lookup_method")?;
    let ValueView::Int(idx) = data.env.get("__mutsu_lookup_candidate_idx")?.view() else {
        return None;
    };
    Some((
        cls.to_string_value(),
        meth.to_string_value(),
        usize::try_from(idx).ok()?,
    ))
}

/// The method-candidate slot of a `Method` *object* (the `Instance` shape
/// `.^find_method` / `.^lookup` builds, possibly with roles mixed in) when an
/// nqp attribute op addresses its `$!do`.
// Cost: O(1).
fn method_object_do_slot(obj: &Value, name: &str) -> Option<(String, String, usize)> {
    if name != "$!do" {
        return None;
    }
    // Roles mixed into the method object (`$m does R`) wrap the instance.
    let obj = match obj.view() {
        ValueView::Mixin(inner, _) => inner.as_ref().clone(),
        _ => obj.clone(),
    };
    let ValueView::Instance { attributes, .. } = obj.view() else {
        return None;
    };
    method_instance_slot(&attributes.as_map())
}

/// The callable a `Method` object's `CALL-ME` invokes: the method's own
/// compiled body as a `Sub` (`__mutsu_method_callable`).
// Cost: O(1).
fn method_object_callable(obj: &Value) -> Option<Gc<SubData>> {
    let obj = match obj.view() {
        ValueView::Mixin(inner, _) => inner.as_ref().clone(),
        _ => obj.clone(),
    };
    let ValueView::Instance { attributes, .. } = obj.view() else {
        return None;
    };
    let callable = attributes.as_map().get(crate::sym!("__mutsu_method_callable"))?.clone();
    match callable.view() {
        ValueView::Sub(data) => Some(data.clone()),
        _ => None,
    }
}

/// The `(class, method, candidate)` slot recorded in a `Method` object's
/// attributes, if it carries one.
// Cost: O(1).
pub(crate) fn method_instance_slot(
    attrs: &crate::value::AttrMap,
) -> Option<(String, String, usize)> {
    let cls = attrs.get("__mutsu_lookup_class")?.to_string_value();
    let meth = attrs.get("__mutsu_lookup_method")?.to_string_value();
    let ValueView::Int(idx) = attrs.get("__mutsu_lookup_candidate_idx")?.view() else {
        return None;
    };
    Some((cls, meth, usize::try_from(idx).ok()?))
}

/// `data` as a direct code object: the same body and captures, marked so a
/// call runs it without entering a wrap chain, and linked back to `data` for
/// its name. A code object that already is direct is answered as itself, so
/// `$!do` keeps its identity across a read and a bind.
// Cost: O(e), e = entries of the captured environment (a copy-on-write clone).
fn direct_code(data: &Gc<SubData>) -> Value {
    if is_direct(data) {
        return Value::sub_value(data.clone());
    }
    let mut direct = (**data).clone();
    direct.is_direct_code = true;
    direct
        .env
        .insert(DO_OWNER_KEY.to_string(), Value::sub_value(data.clone()));
    Value::sub_value(Gc::new(direct))
}

impl Interpreter {
    /// The body bound to routine `data`'s `$!do`, if one was bound. Read-only:
    /// it does not touch the wrap tables.
    // Cost: O(1) when nothing is wrapped; otherwise O(c), c = wrappers on
    // this routine.
    fn bound_do_body(&self, data: &SubData) -> Option<Value> {
        if let Some((cls, meth, idx)) = method_do_slot(data) {
            return self
                .types.registry()
                .method_object_wrap_chain(Some(&data.routine_cell), &cls, &meth, idx)?
                .into_iter()
                .find(|(h, _)| *h == DO_BODY_HANDLE)
                .map(|(_, body)| body);
        }
        self.wrap_chain_of(data)?
            .iter()
            .find(|(h, _)| *h == DO_BODY_HANDLE)
            .map(|(_, body)| body.clone())
    }

    /// `nqp::getattr($code, Code, '$!do')`: the body a call of `target` runs
    /// (the bound body if one was bound, else the declared one), as a direct
    /// code object. Read-only: it does not touch the wrap tables.
    // Cost: O(w + c + e), w = wrapped routines, c = wrappers on this routine,
    // e = entries of the captured environment.
    pub(crate) fn code_do_get(&self, data: &Gc<SubData>) -> Value {
        self.bound_do_body(data)
            .unwrap_or_else(|| direct_code(data))
    }

    /// The code object that holds `data`'s name. Rakudo answers `Code.name`
    /// from `$!do`, so the holder is found by following a routine to its
    /// bound `$!do` body, and a `$!do` copy back to the object it was copied
    /// from, until neither link applies.
    // Cost: O(l * (w + c)), l = links followed (at most `NAME_LINK_LIMIT`),
    // w = wrapped routines, c = wrappers per routine; O(1) for a code object
    // with no `$!do` history while nothing is wrapped.
    pub(crate) fn code_name_holder(&self, data: &Gc<SubData>) -> Gc<SubData> {
        let mut holder = data.clone();
        for _ in 0..NAME_LINK_LIMIT {
            let next = if is_direct(&holder) {
                holder.env.get(DO_OWNER_KEY).cloned()
            } else {
                self.bound_do_body(&holder)
            };
            let Some(next) = next else { break };
            let next = Self::unwrap_callable_mixin(next);
            let ValueView::Sub(next) = next.view() else {
                break;
            };
            holder = next.clone();
        }
        holder
    }

    /// `Code.name` of a `Sub`: the name of its [name holder](Self::code_name_holder).
    // Cost: as `code_name_holder`.
    pub(crate) fn code_name(&self, data: &Gc<SubData>) -> Symbol {
        let holder = self.code_name_holder(data);
        holder.routine_cell.renamed().unwrap_or(holder.name)
    }

    /// `Code.set_name` / `nqp::setcodename`: rename code object `target`
    /// together with the object that holds its name, and `target` itself when
    /// it is a `$!do` copy. A routine whose `$!do` was rebound keeps its own
    /// name field (it keys the wrap chain); its `.name` answers from the body.
    /// Returns `false` when `target` is not a code object.
    // Cost: as `code_name_holder`, plus O(n), n = chars of the new name.
    pub(crate) fn rename_code(&self, target: &Value, name: &str) -> bool {
        let ValueView::Sub(data) = target.view() else {
            return false;
        };
        let holder = self.code_name_holder(&data);
        crate::runtime::methods_sub::rename_code_object(&Value::sub_value(holder.clone()), name);
        if is_direct(&data) && !Gc::ptr_eq(&holder, &data) {
            crate::runtime::methods_sub::rename_code_object(target, name);
        }
        true
    }

    /// The code object a by-name call of `def`, a wrapped routine, runs its
    /// chain through. A chain that is a bound `$!do` body alone (upstream
    /// NativeCall's rebind) never reaches the declared body, so the object
    /// built for the first call is kept on the routine's cell for every later
    /// one, rather than rebuilt with its closure env re-captured on each
    /// (#21074's Trie-creation-native). Any other chain may `callsame` into
    /// the declared body, which runs in the object's captured env, so that
    /// object is built afresh for each call.
    // Cost: O(1) once kept; one code object construction otherwise.
    pub(crate) fn wrapped_routine_call_target(&self, def: &FunctionDef) -> Value {
        let cell = &def.routine_cell();
        if let Some(kept) = cell.do_call_target() {
            return kept;
        }
        let code = self.sub_value_from_function_def(def.clone());
        cell.keep_do_call_target(&code, |chain| {
            matches!(chain, [(handle, _)] if *handle == DO_BODY_HANDLE)
        });
        code
    }

    /// `nqp::bindattr($code, Code, '$!do', $body)`: every later call of
    /// `target` runs `body` with the call's arguments. It replaces any body
    /// bound earlier, and keeps the wrappers already `.wrap`ped around it.
    // Cost: O(w + c + e), as `code_do_get`.
    pub(crate) fn code_do_bind(
        &mut self,
        target: &Value,
        data: &SubData,
        body: &Value,
    ) -> Result<(), RuntimeError> {
        let body_code = Self::unwrap_callable_mixin(body.clone());
        let ValueView::Sub(body_data) = body_code.view() else {
            return Err(RuntimeError::new(format!(
                "nqp::bindattr: Code.$!do must be bound to a code object, got {}",
                crate::value::what_type_name(body)
            )));
        };
        let body = direct_code(&body_data);
        // A method's body is what dispatch runs for its candidate: the
        // innermost entry of that candidate's wrap chain, called with the
        // invocant first, as rakudo calls a Method's `$!do`.
        if let Some((cls, meth, idx)) = method_do_slot(data) {
            self.types.registry_mut()
                .bind_method_do_body(Some(&data.routine_cell), &cls, &meth, idx, body);
            return Ok(());
        }
        self.edit_wrap_chain(target, data, |chain| {
            chain.retain(|(h, _)| *h != DO_BODY_HANDLE);
            chain.insert(0, (DO_BODY_HANDLE, body));
        });
        Ok(())
    }

    /// A method whose traits composed a role with a `CALL-ME` onto its code
    /// object (`$r does Provider[&get, &set]`, AccessorFacade): a call of the
    /// method runs that `CALL-ME` with the invocant first, as rakudo invokes a
    /// code object that does. The body dispatch runs is a closure forwarding
    /// its whole argument list to the composed object's `CALL-ME`; it is bound
    /// as the candidate's innermost wrap-chain entry, like a `$!do` rebind
    /// (#15127).
    // Cost: O(r) to look for the role's `CALL-ME` (r = composed roles); a
    // closure creation and one registry write when there is one.
    pub(crate) fn bind_method_call_me_body(
        &mut self,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
        method_code: &Value,
    ) -> Result<(), RuntimeError> {
        let Some(body) = self.call_me_forwarder(method_code)? else {
            return Ok(());
        };
        self.types.registry_mut().bind_method_do_body(
            None,
            class_name,
            method_name,
            candidate_idx,
            body,
        );
        Ok(())
    }

    /// The same for `candidate`, a multi sub's candidate whose traits composed
    /// a role with a `CALL-ME`: dispatch picks the candidate by its signature,
    /// and running it runs that `CALL-ME` (#23839).
    // Cost: as `bind_method_call_me_body`, plus one `code_do_bind`.
    pub(crate) fn bind_multi_candidate_call_me_body(
        &mut self,
        candidate: &Value,
    ) -> Result<(), RuntimeError> {
        let Some(data) = code_do_target(candidate, "$!do") else {
            return Ok(());
        };
        match self.call_me_forwarder(candidate)? {
            Some(body) => self.code_do_bind(candidate, &data, &body),
            None => Ok(()),
        }
    }

    /// A direct code object forwarding its whole argument list to the
    /// `CALL-ME` a role composed onto `code` provides; `None` without one.
    // Cost: O(r) to look for the role's `CALL-ME` (r = composed roles); a
    // closure creation when there is one.
    fn call_me_forwarder(&mut self, code: &Value) -> Result<Option<Value>, RuntimeError> {
        use std::sync::OnceLock;
        static FACTORY: OnceLock<Vec<crate::ast::Stmt>> = OnceLock::new();
        let Some(view) = self.routine_call_me_view(code) else {
            return Ok(None);
        };
        let stmts = match FACTORY.get() {
            Some(stmts) => stmts,
            None => {
                let (stmts, _) =
                    crate::parser::parse_program("-> $cm { -> |c { $cm.CALL-ME(|c) } }")?;
                FACTORY.get_or_init(|| stmts)
            }
        };
        let factory = self.eval_block_value(stmts)?;
        let forwarder = self.call_sub_value(factory, vec![view])?;
        let ValueView::Sub(forwarder_data) = forwarder.view() else {
            return Ok(None);
        };
        Ok(Some(direct_code(&forwarder_data)))
    }

    /// `nqp::bindattr($method, Code, '$!do', $body)` on a `Method` object:
    /// `body` becomes what dispatch runs for that candidate.
    // Cost: O(c + e), c = wrappers on the candidate, e = entries of the
    // body's captured environment.
    fn bind_method_object_do(
        &mut self,
        cls: &str,
        meth: &str,
        idx: usize,
        body: &Value,
    ) -> Result<Value, RuntimeError> {
        let body_code = Self::unwrap_callable_mixin(body.clone());
        let ValueView::Sub(body_data) = body_code.view() else {
            return Err(RuntimeError::new(format!(
                "nqp::bindattr: Code.$!do must be bound to a code object, got {}",
                crate::value::what_type_name(body)
            )));
        };
        let direct = direct_code(&body_data);
        self.types.registry_mut()
            .bind_method_do_body(None, cls, meth, idx, direct);
        Ok(body.clone())
    }

    /// The `$!do` (and `$!signature`) case of the nqp attribute ops, and a
    /// class HOW's `@!BUILDPLAN`/`@!BUILDALLPLAN` (`nqp_buildplan_attr`), and a
    /// bind of a promise's `$!dynamic_context` (`promise_dynamic_scope`), shared
    /// by the generic op table, the VM's `NqpAttrC` site and TRIR. `None`
    /// when `obj`/`name` do not address such a code object attribute, and
    /// the caller's ordinary
    /// attribute body runs. A read answers the body; a bind answers `Ok(())`
    /// and the caller hands back what its op returns (the value, or the
    /// invocant for `p6bindattrinvres`).
    // Cost: O(1) when it declines; otherwise as `code_do_get` / `code_do_bind`.
    pub(crate) fn nqp_code_do_attr(
        &mut self,
        obj: &Value,
        name: &str,
        bind: Option<&Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        if let Some(served) = self.nqp_buildplan_attr(obj, name, bind) {
            return Some(served);
        }
        if name == "$!dynamic_context"
            && let Some(ctx) = bind
        {
            return self
                .bind_promise_dynamic_scope(obj, ctx)
                .then(|| Ok(ctx.clone()));
        }
        if name == "$!signature" {
            let code = Self::unwrap_callable_mixin(obj.clone());
            let ValueView::Sub(data) = code.view() else {
                return None;
            };
            return Some(Ok(match bind {
                None => self.sub_signature_value(&data),
                Some(signature) => {
                    data.routine_cell.bind_signature(signature.clone());
                    signature.clone()
                }
            }));
        }
        let Some(data) = code_do_target(obj, name) else {
            // A `Method` object `.^find_method` / `.^lookup` handed out: its
            // `$!do` is its candidate's body for dispatch (ADR-11827 §2.4).
            let (cls, meth, idx) = method_object_do_slot(obj, name)?;
            return Some(match bind {
                // A body bound earlier, else the method's own body as a
                // direct code object, as rakudo's `$!do` is (#21190).
                None => Ok(self
                    .types.registry()
                    .method_wrap_chain(&cls, &meth, idx)
                    .and_then(|chain| chain.into_iter().find(|(h, _)| *h == DO_BODY_HANDLE))
                    .map(|(_, body)| body)
                    .or_else(|| method_object_callable(obj).map(|data| direct_code(&data)))
                    .unwrap_or(Value::NIL)),
                Some(body) => self.bind_method_object_do(&cls, &meth, idx, body),
            });
        };
        Some(match bind {
            None => Ok(self.code_do_get(&data)),
            Some(body) => self.code_do_bind(obj, &data, body).map(|()| body.clone()),
        })
    }
}
