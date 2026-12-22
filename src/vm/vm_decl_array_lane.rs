//! The `my @x = <list>` declaration lane: a fresh untyped array declared from
//! a finite list (#19865).
//!
//! The general store (`exec_set_local_op_inner`) runs the whole container
//! cascade for it: Proxy fetches, Seq reification and the lazy-array rules,
//! the typed-container coercion, the shaped and jagged probes, the `Nil` decay
//! to the element default, the circular-reference fixup, and the frame-env
//! mirror under the main-alias spelling. A `split` result assigned to a
//! `my @parts` in a loop spent ~12.5k instructions there per iteration.
//!
//! For the shape below, all of it reduces to "the slot holds a new Array of
//! the list's elements, itemized as the general path itemizes them":
//!
//! * a declaration carrying only its own marks (no bind, rebind, constant,
//!   shaped declaration, `array_share` or trait initializer);
//! * a plain `@` lexical whose declaration in this chunk is untyped
//!   (`DeclaredConstraint::Untyped`): the static env-free checks hold
//!   ([`ENV_FREE_DECL_ARRAY`]: no duplicate name, no reflective capture, no
//!   `our`/`state` locals, no capture cell) and so do the dynamic ones
//!   `env_free_decl_slot` asks. A slot read by name (`needs_env_sync`, which
//!   every `@x.method` call site sets) also gets the env mirror the general
//!   store writes, unless the env holds a cell there (a reference push shares
//!   one), which the general store detaches; a slot nothing reads by name is
//!   left to the general store whenever the env holds its name at all;
//! * a right-hand side that is an `Array`/`List`, or a Seq whose values are
//!   all there or come from a built-in iterator (a user iterator may make the
//!   target lazy), with no `Nil` element (which decays to the element
//!   default), no container element (a Proxy, a variable reference, a
//!   Scalar or element cell: the general path fetches or decontainerizes
//!   them) and no element holding the slot's previous array (a circular
//!   store).
//!
//! The declaration bookkeeping the general store runs unconditionally runs
//! here too, and the container is stamped with its variable name
//! (`@x.VAR.name`), as `exec_set_local_op_body` stamps it.
//!
//! [`ENV_FREE_DECL_ARRAY`]: crate::opcode::ENV_FREE_DECL_ARRAY

use super::*;
use crate::binding_desc::DeclaredConstraint;
use crate::value::ArrayKind;

impl Interpreter {
    /// Try the lane for the `SetLocal` of slot `idx`; `Ok(true)` when the
    /// store was done (the value popped), `Ok(false)` with nothing consumed.
    /// An error is the right-hand side's own (reifying its Seq).
    // Cost: O(n), n = elements of the right-hand side (the copy into the new
    // Array and the element probes), plus O(1) of flag and slot probes.
    pub(super) fn exec_set_local_decl_array_fast(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> Result<bool, RuntimeError> {
        let idx = idx as usize;
        if !self.mark_ctx.only_declaration_marks()
            || self.array_share_context().get()
            || self.trait_init_context().get()
        {
            return Ok(false);
        }
        let Some(desc) = code.binding_descs.get(idx) else {
            return Ok(false);
        };
        if !desc.flags.simple_array_local()
            || code.declared_constraint(idx) != DeclaredConstraint::Untyped
        {
            return Ok(false);
        }
        let Some(name) = code.locals.get(idx) else {
            return Ok(false);
        };
        if self.env_free_array_decl_slot(code, name, idx).is_none()
            || !self.set_local_scalar_metadata_lanes_clear(code, idx, desc)
        {
            return Ok(false);
        }
        // A reference push (`@k.push(@row)`) shares a cell with its source
        // through the env, by name, and a later push looks the name up there
        // first. The general store overwrites that entry on every declaration:
        // it detaches a `ContainerRef` there, and otherwise writes the mirror
        // with `set_env_with_main_alias`. A slot read by name
        // (`ENV_FREE_DECL_ARRAY_SYNCED`) gets that same mirror write below, so
        // only the detaching case is left to the general store; a slot
        // nothing reads by name gets no mirror, so the lane leaves any name
        // the env holds to the general store. A name never written to an env
        // answers either question from its symbol alone.
        let Some(sym) = code.locals_sym.get(idx).copied() else {
            return Ok(false);
        };
        let synced =
            code.env_free_decl_static(idx) & crate::opcode::ENV_FREE_DECL_ARRAY_SYNCED != 0;
        if crate::symbol::maybe_env_key(sym)
            && if synced {
                self.env()
                    .get_for(name, Some(sym))
                    .is_some_and(Value::is_container_ref)
            } else {
                self.env().contains_key_sym(sym)
            }
        {
            return Ok(false);
        }
        let old_gc = match self.locals[idx].view() {
            ValueView::Array(gc, _) => Some((*gc).clone()),
            // A cell a reference push shared through the slot.
            ValueView::ContainerRef(_) => return Ok(false),
            _ => None,
        };
        self.own_stack_top_seq_for_store('@')?;
        let Some(rhs) = self.stack.last() else {
            return Ok(false);
        };
        let contents = match rhs.view() {
            ValueView::Array(_, ArrayKind::Array | ArrayKind::List) => {
                crate::value::array_coerce::coerce_finite_to_array(rhs.clone())
            }
            ValueView::Seq(body)
                if !matches!(
                    body.view(),
                    crate::value::SeqView::ItemSeq | crate::value::SeqView::ItemList
                ) =>
            {
                if body.needs_touch() {
                    if body.unpulled_iterator().is_some() {
                        return Ok(false);
                    }
                    // The declaration copies the values out and holds the
                    // only handle on the Seq, so a not-yet-run array
                    // `.grep` need not alias its matches to the source's
                    // slots, as in the general store (#22291).
                    crate::value::SeqBody::drop_grep_aliasing_if_unshared(&body);
                    let body = std::sync::Arc::clone(&body);
                    self.reify_seq_body(&body)?;
                }
                let Some(rhs) = self.stack.last() else {
                    return Ok(false);
                };
                crate::value::array_coerce::coerce_finite_to_array(rhs.clone())
            }
            _ => return Ok(false),
        };
        let ValueView::Array(new_gc, ArrayKind::Array) = contents.view() else {
            return Ok(false);
        };
        if new_gc.value_type.is_some()
            || new_gc.declared_type.is_some()
            || new_gc.default.is_some()
            || new_gc.shape.is_some()
            || new_gc.iter().any(|v| {
                v.is_nil()
                    || matches!(
                        v.view(),
                        ValueView::Proxy { .. }
                            | ValueView::VarRef { .. }
                            | ValueView::Scalar(..)
                            | ValueView::ContainerRef(..)
                            | ValueView::ContainerView(..)
                            | ValueView::HashEntryRef { .. }
                            | ValueView::LazyThunk(..)
                            | ValueView::Slip(..)
                    )
                    || old_gc.as_ref().is_some_and(|old| {
                        matches!(v.view(), ValueView::Array(g, _) if crate::gc::Gc::ptr_eq(&g, old))
                    })
            })
        {
            return Ok(false);
        }
        drop(old_gc);
        // -- committed: from here the store cannot fall back --
        self.stack.pop();
        self.mark_ctx.consume_for_store();
        // The declaration steps the general store runs unconditionally.
        self.clear_decl_name_markers(name, Some(sym));
        // `my @copy = @src` shares `@src`'s payload until here: the stored
        // container is detached from every other holder, as the general
        // store's own list assignment detaches it.
        let mut stored = contents.into_list_assignment_container();
        stored.stamp_descriptor_name(name);
        if synced {
            // The env mirror of a fresh `my @x`. The general store writes it
            // with `set_env_with_main_alias`, whose alias maintenance cost
            // ~2.9k instructions here (five name interns among it) and none
            // of whose branches applies to this declaration:
            // * the compunit and `our` redirects serve writes to an existing
            //   variable; a `my` declaration is a new binding of this routine
            //   (as `set_env_plain_lexical` documents for a plain scalar);
            // * the process-dynamic, twigil, operator and `Main::`/`OUR::`
            //   forms need a `*` twigil, `::` or an `&infix:<..>` spelling,
            //   which a `simple_array_local` name does not have;
            // * the write-through into an env `ContainerRef` was declined
            //   above.
            // What is left is the carrier log, the placeholder probe and one
            // symbol-keyed insert: `set_env_plain_lexical`.
            self.set_env_plain_lexical(name, Some(sym), stored.clone());
        }
        self.locals[idx] = stored;
        Ok(true)
    }
}
