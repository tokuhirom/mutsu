#[cfg(feature = "jit")]
use super::vm_lean_store_slot::LeanStoreSlot;
use super::vm_type_object_attributes::{attribute_refusal, is_mixed_in_type_object};
use super::*;
use crate::binding_desc::DeclaredConstraint;
use crate::meta_ns::MetaNs;
use crate::value::ValueMap;

impl Interpreter {
    /// If `name` is a raw `\target` bound to a multi-dim slice lvalue (marked at
    /// bind time by `is_multidim_slice_cells`) whose current value `holder` is a
    /// non-empty list of `ContainerRef` cells, distribute `rhs` element-wise
    /// through the cells (mutating the real nested container) and return the
    /// value to push as the assignment result. Returns `None` when this is not
    /// such a binding, so the caller falls back to normal assignment.
    ///
    /// The bind-time marker — NOT "all elements are cells" — is the trigger:
    /// `.grep`'s rw-topic promotion can also leave a cell-list in an unrelated
    /// scalar (`$x = $x.grep(...)`, roast S03-operators/assign.t) that must keep
    /// plain replace semantics.
    pub(crate) fn distribute_bound_multidim_slice(
        &mut self,
        name: &str,
        holder: &Value,
        rhs: &Value,
    ) -> Option<Result<(), RuntimeError>> {
        if name.starts_with('@') || name.starts_with('%') || name.starts_with('&') {
            return None;
        }
        // Only a value the bind marked as a slice distributes (ADR-0097:
        // the mark lives on the bound value, not under a name-keyed key).
        if !holder.is_bound_slice() {
            return None;
        }
        match holder.view() {
            ValueView::Array(items, ..)
                if !items.is_empty()
                    && items
                        .iter()
                        .all(|v| v.is_container_ref() || v.is_hash_entry_ref_value()) => {}
            _ => return None,
        }
        Some(self.store_into_bound_positional(holder, rhs))
    }

    /// `:=` bind of a Positional value to an `@`-sigiled target: preserves the
    /// container type (e.g. List stays List) instead of copying into a fresh
    /// Array. Shared by the SetLocal path (`my @x := ...`) and the SetGlobal
    /// path (`@!attr := ...`, `our @x := ...`).
    ///
    /// Type-check: only Positional values can be bound to @-sigiled vars.
    /// A single-index terminal element bind (`@x := @array[2]`) may arrive
    /// here as a `ContainerRef` cell (promoted so a later whole-array
    /// assignment writes through the source element) — decont it first so the
    /// Positional check inspects the actual bound value, not the cell wrapper.
    pub(crate) fn bind_positional_value(
        &mut self,
        name: &str,
        raw_popped: &Value,
    ) -> Result<Value, RuntimeError> {
        // A Proxy binds as the container itself, after its FETCHed value passes
        // the Positional check (rakudo checks the FETCHed value: a Proxy
        // answering an Array binds, one answering `5` fails the binding).
        // AttrX::Mooish binds an `AttrProxy` to `@!attr` this way.
        if raw_popped.is_proxy_value() {
            let fetched = self.auto_fetch_proxy(raw_popped)?;
            self.bind_positional_value(name, &fetched)?;
            return Ok(raw_popped.clone());
        }
        let decontained_popped = raw_popped.deref_container();
        // An itemized `$a` (`my $a = [5, 6, 7] but M`) reaches the bind as a
        // `Scalar` around the mixin: the Positional check reads what it holds.
        let decontained_popped = match decontained_popped.view() {
            ValueView::Scalar(inner) => inner.clone(),
            _ => decontained_popped,
        };
        // `but`/`does` wraps the value in a `Mixin` view, which none of the
        // arms below matched — so `my @p := <a b> but R` failed the bind even
        // though `$p ~~ Positional` (a different oracle) answered True. A
        // composition can only ADD to what the wrapped value does, so a mixin
        // is Positional exactly when its inner value is, or when one of the
        // composed roles is/does `Positional`.
        let mut mixin_composes_positional = false;
        let decontained_popped = match decontained_popped.view() {
            ValueView::Mixin(inner, mixins) => {
                mixin_composes_positional = mixins.keys().any(|k| {
                    k.strip_prefix("__mutsu_role__")
                        .is_some_and(|role| role == "Positional")
                });
                inner.as_ref().clone()
            }
            _ => decontained_popped,
        };
        let is_positional = mixin_composes_positional
            || match decontained_popped.view() {
                ValueView::Array(..)
                | ValueView::LazyList(_)
                | ValueView::Slip(_)
                | ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::GenericRange { .. }
                | ValueView::Uni { .. }
                | ValueView::Nil => true,
                // A Seq itself does PositionalBindFailover, not Positional.
                // Its `.cache`/`.List` handle presents as a List without
                // forcing the shared SeqBody and can bind to an @ variable.
                ValueView::Seq(body) => matches!(
                    body.view(),
                    crate::value::SeqView::List | crate::value::SeqView::ItemList
                ),
                // A Positional TYPE OBJECT binds too (`my @x := Positional[Dog]`,
                // JSON::Unmarshal's attribute-type flow): raku accepts it and
                // `.of` reads the parametric element type.
                ValueView::Package(name) => {
                    let n = name.resolve();
                    let base = n.split('[').next().unwrap_or(&n);
                    matches!(
                        base,
                        "Positional" | "Array" | "List" | "Seq" | "Slip" | "Range" | "Buf" | "Blob"
                    ) || self
                        .types
                        .class_composed_roles(base)
                        .is_some_and(|roles| roles.iter().any(|r| r == "Positional"))
                }
                // Instance objects are Positional only if they implement
                // the Positional role (or Array subclass etc.), but not
                // Failure or arbitrary classes.
                ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } => {
                    let cn = class_name.resolve();
                    matches!(
                        cn.as_str(),
                        "Array"
                            | "List"
                            | "Slip"
                            | "Seq"
                            | "Range"
                            | "Buf"
                            | "Blob"
                            | "utf8"
                            | "buf8"
                            | "buf16"
                            | "buf32"
                    ) || self
                        .types.class_composed_roles(&cn)
                        .is_some_and(|roles| roles.iter().any(|r| r == "Positional"))
                        || attributes.contains_key(crate::symbol::wk::array_storage())
                        // Positional reached through a composed role's own
                        // roles (`role R does Positional`, `class C does R`).
                        || self.type_matches_value("Positional", raw_popped)
                }
                _ => false,
            };
        if !is_positional {
            let message = self.container_binding_message("Positional", raw_popped);
            let mut attrs = std::collections::HashMap::new();
            attrs.insert("got".to_string(), raw_popped.clone());
            attrs.insert(
                "expected".to_string(),
                Value::package(crate::sym!("Positional")),
            );
            attrs.insert("symbol".to_string(), Value::str_from(name));
            attrs.insert("message".to_string(), Value::str(message.clone()));
            let ex = Value::make_instance(crate::sym!("X::TypeCheck::Binding"), attrs);
            let mut err = RuntimeError::new(message);
            err.exception = Some(Box::new(ex));
            return Err(err);
        }
        Ok(match raw_popped.view() {
            // `:=` binds the container itself rather than copying values
            // into a fresh Array, so — unlike plain `=` assignment, which
            // must stay conservative about mutation support (see
            // docs/lazy-arrays.md L2) — ANY genuinely-lazy list (gather
            // coroutine, infinite sequence/closure spec, lazy pipe, scan)
            // can be bound without forcing. A *plain* (non-`lazy`-marked)
            // gather is `.is-lazy` False (`is_genuinely_lazy()` alone
            // would miss it) but binding must still not force it — that
            // is the whole point of `:=` vs `=` (t/gather-lazy.t tests
            // 1/3) — so `coroutine.is_some()` is checked too. A binding keeps
            // the list it is given, as rakudo's does: `my @i := (1..*).list`
            // is a `List` that renders `(...)` (ADR-19760 §6).
            // So does one that waits for its values (`$channel.list`).
            ValueView::LazyList(list)
                if list.coroutine.is_some() || list.is_genuinely_lazy() || list.is_cat_pull() =>
            {
                raw_popped.clone()
            }
            ValueView::LazyList(list) => Value::real_array(self.force_lazy_list_vm(&list)?),
            ValueView::Seq(body) if body.is_io_lines_source() => {
                let body = std::sync::Arc::clone(&body);
                let pulled = self.reify_seq_body(&body)?;
                Value::real_array(pulled)
            }
            // `@a := $x` strips the Scalar container: the @-var binds the
            // Array itself (same backing data, plain kind), not the item.
            ValueView::Array(items, kind) if kind.is_itemized() => {
                Value::array_with_kind(items.clone(), kind.decontainerize())
            }
            _ => raw_popped.clone(),
        })
    }

    /// The plain `$x = <ordinary scalar>` store: an already-declared user
    /// scalar, no store-flavour mark pending, and none of the rare metadata
    /// lanes the full cascade exists to serve in play. Returns `false` without
    /// touching the stack or any flag when a guard fails, so the caller falls
    /// through to [`Interpreter::exec_set_local_op`]'s full path unchanged.
    ///
    /// `exec_set_local_op_inner` is ~2,000 lines of store-*flavour* cascade, and
    /// a plain scalar store fell through all of it: 746 instructions of self
    /// cost per store, 21.6% of a `while` loop that does nothing but compare,
    /// add and store ([#8094](https://github.com/tokuhirom/mutsu/issues/8094)).
    /// None of it applied. The cost was not one hot spot but a dozen inert
    /// helpers at 20-60 instructions each — `maybe_tied_store_reassign` on a
    /// name with no `@`/`%` sigil, `scalar_attr_type_constraint` on a name with
    /// no twigil, `reset_atomic_var_key` with no atomic variable in the program,
    /// and so on — which is exactly the shape that a single up-front decision
    /// removes and no local fix does.
    ///
    /// The decision splits in two. The **compile-time** half is
    /// [`CompiledCode::simple_scalar_local_desc`]: the slot's name settles every
    /// sigil / twigil / attribute / topic / term / anon branch at compile time,
    /// where it is already known. The **runtime** half is the guards below, each
    /// of which names the branch of the full path it stands in for; every one is
    /// a flag load, a tag probe or an `is_empty`, and the single env probe is the
    /// one the full path would run anyway. A guard that fails is never wrong —
    /// it just takes the (unchanged) slow path.
    #[inline]
    /// True when `idx` is the *source* slot of a recorded `:=` bind pair, i.e.
    /// when a write to it has to be propagated into the alias's slot by
    /// [`Interpreter::exec_set_local_op_inner`]'s reverse-propagation loop.
    ///
    /// That loop is the only thing `local_bind_pairs` makes the full store do,
    /// and it fires on exactly one condition: `source == idx`, or `source` being
    /// a slot the *forward* alias-chain walk just wrote. The forward walk is
    /// itself gated on `env::closure_meta_keys_possible()`, which the caller
    /// checks separately — so on any store the fast path can serve, the walk
    /// wrote nothing and `source == idx` is the whole test.
    ///
    /// Asking that question per slot rather than per program is what makes the
    /// narrowing worth having. `local_bind_pairs` is frame-global: **one**
    /// `my $x := $y` anywhere in a scope used to push every plain scalar store
    /// in that scope onto the full ~2,000-line cascade, including stores to
    /// variables the binding cannot reach. `benchmarks/bench-threads-serial.raku`
    /// is the measured case — its single `my $sref := $seed` taxed the loop
    /// counter and the accumulator of every loop in the file, and a bare
    /// `$s = $s + ($i +& 255)` loop ran 1.87x slower for it (~480 -> ~905 ns
    /// per iteration) with no array and no thread in sight.
    ///
    /// The pairs are scalar-only (a `@`/`%` bind is served by a shared
    /// `ContainerRef` cell and returns before the pair is recorded) and there are
    /// never many of them, so the scan is over a handful of `usize`s at most.
    fn slot_is_bind_pair_source(&self, idx: usize) -> bool {
        self.local_bind_pairs
            .iter()
            .any(|&(source, _)| source == idx)
    }

    /// True when local slot `idx` carries `:=`/sigilless binding metadata of its
    /// own — a `__mutsu_sigilless_alias::<name>` entry for the full store's
    /// forward alias-chain walk, or a `__mutsu_sigilless_readonly::<name>`
    /// marker that can reject the write.
    ///
    /// This replaces two process-global latches in the fast path's gate with the
    /// per-slot question they stand for. `__mutsu_sigilless_*` keys are created
    /// by any `:=` bind with a variable source, `my $x := $y` included, and both
    /// latches are monotonic — so a single such binding anywhere used to push
    /// *every* plain scalar store in the process onto the full ~2,000-line
    /// cascade, including stores to variables that binding cannot reach. That is
    /// the dominant cost of `benchmarks/bench-threads-serial.raku`, whose one
    /// `my $sref := $seed` taxed the loop counter and accumulator of every loop
    /// in the file: a bare `$s = $s + ($i +& 255)` loop ran 1.87x slower for it
    /// (~480 -> ~905 ns per iteration), with no array and no thread in sight.
    ///
    /// The narrowing is exact rather than heuristic. Both consumers the gate
    /// stands in for are addressed by THIS slot's own key: the forward walk
    /// starts at `code.alias_sym(idx)` and does nothing when that key is absent,
    /// and the readonly refusal reads `code.readonly_sym(idx)`. The other two
    /// key families [`crate::env::closure_meta_keys_possible`] lumps in
    /// (`__mutsu_state_key::`, `__mutsu_predictive_seq_iter::`) have no
    /// consumer on the store path at all.
    ///
    /// Only the ALIAS key is asked here; the readonly marker is asked by
    /// `slot_has_sigilless_readonly_marker`.
    ///
    /// A program that never made a sigilless/`:=` binding answers with one
    /// relaxed atomic load and reaches no env at all, exactly as before.
    ///
    /// The per-slot answer itself is an env probe (~48 instructions), so it is
    /// filtered first by [`crate::sigilless_alias_index::alias_key_possible`],
    /// a bit per alias key ever written, filled at the env tier funnel every
    /// key passes through. The whole-program latch it replaces here let one
    /// unrelated `my @u := @d` make every scalar store in the process pay the
    /// probe (#10691); now only stores to a name some bind actually aliased do.
    /// No "any alias yet" latch precedes the bit test: it answers a program that
    /// never binds too, and a latch made one unrelated bind change every
    /// store's cost.
    // Cost: O(1) — one relaxed load, plus one env probe when the key may exist.
    #[inline(always)]
    fn slot_has_sigilless_meta(
        &self,
        code: &CompiledCode,
        idx: usize,
        desc: &crate::binding_desc::BindingDesc,
    ) -> bool {
        let Some(sym) = desc.alias_sym.or_else(|| code.alias_sym(idx)) else {
            return false;
        };
        crate::sigilless_alias_index::alias_key_possible(sym) && self.env().contains_key_sym(sym)
    }

    /// Everything [`Self::exec_set_local_scalar_fast`] checks *before* it
    /// commits, minus the two value-shape probes (which differ per caller):
    /// the slot's name, the pending store flavours, and the metadata lanes.
    ///
    /// Extracted so `OpCode::ConcatAssignLocal`'s in-place append can ask the
    /// same question before writing a local slot directly. Two copies of this
    /// list would drift, and a drifted copy would take the in-place path on a
    /// store the full path was about to treat specially — silently, since the
    /// specialness is exactly what would be skipped.
    pub(super) fn set_local_scalar_fast_metadata_clear(
        &self,
        code: &CompiledCode,
        idx: usize,
    ) -> bool {
        self.set_local_scalar_fast_metadata_clear_except_type(code, idx)
            && !slot_type_constraint_possible(code, idx)
    }

    /// [`Self::set_local_scalar_fast_metadata_clear`] minus the typed-lexical
    /// term. See [`crate::vm::vm_var_assign_set_local::slot_type_constraint_possible`].
    pub(super) fn set_local_scalar_fast_metadata_clear_except_type(
        &self,
        code: &CompiledCode,
        idx: usize,
    ) -> bool {
        self.metadata_clear_except_type_impl::<false>(code, idx)
    }

    /// [`Self::set_local_scalar_fast_metadata_clear_except_type`], with the
    /// terms a `vm_lean_store_slot::LeanStoreSlot` settled at JIT compile time skipped when
    /// `LEAN` (see `Self::exec_set_local_scalar_lean`).
    // Cost: O(1).
    #[inline(always)]
    fn metadata_clear_except_type_impl<const LEAN: bool>(
        &self,
        code: &CompiledCode,
        idx: usize,
    ) -> bool {
        // The slot's name makes every name-derived branch inert (see the
        // bitmap's doc), and there is no `@`/`%`/`&`/attribute slot in play for
        // the wrapper's tied-store, `our`-sync and attribute-mirror steps either.
        let desc = if LEAN {
            code.binding_descs.get(idx)
        } else {
            code.simple_scalar_local_desc(idx)
        };
        let Some(desc) = desc else {
            return false;
        };
        // A plain `=` into an existing variable: no bind, rebind, `constant`,
        // declaration, explicit initializer or array-share flavour is pending,
        // so every `is_bind` / `is_vardecl` / `is_constant` branch is inert —
        // and, since nothing is set, nothing needs consuming either. The
        // declaration flag also being clear is what makes the wrapper's
        // `box_decl` / `stamp_decl_name` / `our`-sync steps inert.
        if !self.mark_ctx.store_flags_clear() {
            return false;
        }
        !self.locals.get(idx).is_some_and(Value::is_bound_slice)
            && self.metadata_lanes_clear_impl::<LEAN>(code, idx, desc)
    }

    /// The metadata-lane half of [`Self::set_local_scalar_fast_metadata_clear_except_type`],
    /// without the pending-flag question, so the declaration lane
    /// (`vm_decl_lane.rs`) asks the very same list instead of keeping a copy
    /// that could drift.
    #[inline]
    pub(super) fn set_local_scalar_metadata_lanes_clear(
        &self,
        code: &CompiledCode,
        idx: usize,
        desc: &crate::binding_desc::BindingDesc,
    ) -> bool {
        !self.locals.get(idx).is_some_and(Value::is_bound_slice)
            && self.metadata_lanes_clear_impl::<false>(code, idx, desc)
    }

    /// [`Self::set_local_scalar_metadata_lanes_clear`] for a slot whose cell
    /// the caller has seen holding a plain scalar
    /// (`is_plain_scalar_store_slot`): such a slot is no bound slice, so the
    /// first lane, which derefs the cell to ask, is settled (#7573).
    // Cost: O(1).
    #[inline]
    pub(super) fn set_local_plain_cell_metadata_lanes_clear(
        &self,
        code: &CompiledCode,
        idx: usize,
        desc: &crate::binding_desc::BindingDesc,
    ) -> bool {
        self.metadata_lanes_clear_impl::<false>(code, idx, desc)
    }

    /// [`Self::set_local_scalar_metadata_lanes_clear`]; `LEAN` skips the
    /// `our`-locals term a `vm_lean_store_slot::LeanStoreSlot` settled.
    // Cost: O(1).
    #[inline(always)]
    fn metadata_lanes_clear_impl<const LEAN: bool>(
        &self,
        code: &CompiledCode,
        idx: usize,
        desc: &crate::binding_desc::BindingDesc,
    ) -> bool {
        // Every metadata lane the store would otherwise consult, in the order
        // the full path consults them. (The first, a bound slice in the slot,
        // is asked by the callers: a cell's own lane settles it.) All are monotonic "has this program ever
        // done X" latches or empty-collection tests, so the common program
        // answers the whole block with a handful of loads:
        //   - a sigilless multi-dim slice bind to distribute through
        //     (`distribute_bound_multidim_slice`),
        //   - a `:=`-bound non-Scalar holder whose binding a store replaces
        //     (`seat_bound_decont_slot`),
        //   - a pending alias bind to resolve, or a recorded bind pair that
        //     this slot is the SOURCE of (see `slot_is_bind_pair_source`),
        //   - an `is default(...)` value to substitute for a stored `Nil`,
        //   - (a typed lexical whose constraint has to be checked and coerced
        //     used to be tested here; it moved to
        //     `slot_type_constraint_possible`, which the scalar-store fast
        //     path answers against the incoming value instead of declining
        //     outright),
        //   - an atomic-variable cell to detach the name from,
        //   - a `state`/predictive-`Seq` closure-metadata key anywhere in the
        //     program,
        //   - a sigilless-readonly marker that would reject the write,
        //   - a `:=` alias chain hanging off THIS slot to walk forward (see
        //     `slot_has_sigilless_meta`),
        //   - a declaration still in flight on another thread.
        //
        // `use fatal` / a `try` body is no such lane: a store never throws
        // for a `Failure`, the call that returned it does
        // (`FatalizeCallResult`), so the general store does not ask either.
        //
        // Three lanes used to be asked as whole-program latches and are now
        // asked of THIS store (#9494 -- a program that loads a module such as
        // Text::CSV sets all three, which put every scalar store in it on the
        // full cascade):
        //   - `is default(...)`: the full path consults a scalar's default
        //     only for a `Nil` store, and both callers' payload probes exclude
        //     `Nil` (`is_plain_scalar_store_payload`; `~=` stores a `Str`);
        //   - the sigilless-readonly refusal reads this slot's own marker
        //     (`code.readonly_sym(idx)`), so only a set marker declines;
        //   - `__mutsu_state_key::`/`__mutsu_predictive_seq_iter::` keys have
        //     no consumer on the store path at all.
        !(self
            .locals
            .get(idx)
            .is_some_and(Value::is_bound_decont_holder)
            || !self.coherence.pending_alias_bind_names.is_empty()
            || self.slot_is_bind_pair_source(idx)
            || self.slot_has_sigilless_readonly_marker(code, idx)
            || code
                .locals
                .get(idx)
                .is_none_or(|name| crate::runtime::atomic_names::atomic_name_possible(name))
            || self.slot_has_sigilless_meta(code, idx, desc)
            || (!LEAN && !code.our_locals.is_empty()))
    }

    /// Whether this slot's sigilless-readonly marker is set: the condition the
    /// full path's readonly refusal starts from. One relaxed load in a program
    /// that never created such a marker; otherwise one env probe.
    // Cost: O(1), plus one env lookup once any marker exists.
    #[inline]
    fn slot_has_sigilless_readonly_marker(&self, code: &CompiledCode, idx: usize) -> bool {
        // `maybe_env_key` first: a marker key that was never written anywhere
        // (the common name, even in a program that has bound some other
        // sigilless name) is answered by one flag-word read, where `get_sym`
        // hashes the frame's own overlay before it can say so (#15981).
        self.sigilless_slot_readonly_marked(code, idx)
    }

    /// Whether the typed branch of the full store path would be the IDENTITY
    /// for `value` in this slot — the one question
    /// [`Self::exec_set_local_scalar_fast`] asks that
    /// `set_local_scalar_fast_metadata_clear` cannot, because it needs the
    /// incoming value.
    ///
    /// `my int $i` made every store to `$i` decline the fast path and run the
    /// ~2,000-line cascade, at **873 instructions per store** — the single
    /// largest cost in both an `nqp::add_i` loop (22.0%) and a plain
    /// `$j = $j + 1` loop (25.8%), byte-identical in the two, and none of it
    /// about `nqp::` ([#8830](https://github.com/tokuhirom/mutsu/issues/8830),
    /// [#8831](https://github.com/tokuhirom/mutsu/issues/8831)).
    ///
    /// **Where the constraint comes from.** Since #8877 the slot's own
    /// declaration answers first — [`DeclaredConstraint`], baked by the
    /// compiler at the `SetVarType*` emit point. A slot the chunk did not
    /// declare, or declared in a way the bake cannot describe (two different
    /// constraints on one slot, a trait that rewrites it at run time), reads
    /// `Unrecorded`/`Conflicting` and falls through to the env probe below,
    /// which is what every slot did before. The two agree by construction:
    /// `parse_container_constraint` stores a *scalar's* constraint as the
    /// trimmed declaration text, which is exactly what the bake classifies —
    /// and only scalars are baked, because `@a`/`%h` do get rewritten
    /// (`my Int %h{Str}` splits).
    ///
    /// Nothing here is assumed about the *value*. The three steps the typed
    /// branch runs are each checked to be a no-op for this exact
    /// (constraint, value) pair, and anything else declines:
    ///
    /// * `type_matches_value` — a native scalar constraint against a value
    ///   already carrying that tag.
    /// * `try_coerce_value_for_constraint` — returns `Ok(value)` unchanged
    ///   once past the coercion arm, which a `(...)`-free name cannot enter,
    ///   *provided* no subset can redirect the name. Hence the
    ///   `subsets_keep_core_names()` term: a `subset int of ...` would make the
    ///   constraint mean something else, and then this must not fire.
    /// * `wrap_native_int_by_constraint` — the identity for `int`/`int64`
    ///   given a non-`BigInt`, non-`Bool` integer (the width check only
    ///   rejects a `BigInt`), and for `str`/`num`/`num64`, which are not
    ///   native *int* types and are not `num32` (the one width that
    ///   truncates).
    ///
    /// The narrower widths (`int8`, `uint32`, `num32`, ...) are deliberately
    /// NOT here: each wraps or truncates, so the store is not the identity and
    /// the cascade has real work to do.
    pub(super) fn native_typed_store_is_identity(
        &self,
        code: &CompiledCode,
        idx: usize,
        value: &Value,
    ) -> bool {
        // The slot's own declaration already answered this, at compile time —
        // see `DeclaredConstraint`. Only `Unrecorded`/`Conflicting` fall
        // through to the env probe this replaces, which was 138 instructions
        // per store and 9.2% of an `nqp::add_i` loop (#8877).
        //
        // `Untyped` is asked before the subset test below: a slot its own
        // declaration proved to carry no constraint has nothing a subset could
        // redirect, so a program that loaded any module declaring a subset
        // (Cro's) kept every untyped `my $x = ...` in a loop off the
        // declaration lane for no reason (#9170).
        if code.declared_constraint(idx) == DeclaredConstraint::Untyped {
            return true;
        }
        // A subset declared under a core type's name redirects the constraint,
        // which would no longer be self-describing. One of another name (any
        // module's `subset PosInt of Int`) changes nothing here.
        if !self.types.subsets_keep_core_names() {
            return false;
        }
        match code.declared_constraint(idx) {
            DeclaredConstraint::NativeInt => return matches!(value.view(), ValueView::Int(_)),
            // A non-negative `Int` is stored as it is; a negative one wraps.
            DeclaredConstraint::NativeUint => {
                return matches!(value.view(), ValueView::Int(n) if n >= 0);
            }
            DeclaredConstraint::NativeStr => return matches!(value.view(), ValueView::Str(_)),
            DeclaredConstraint::NativeNum => return matches!(value.view(), ValueView::Num(_)),
            // A narrow width wraps and a class constraint type-checks, so the
            // typed branch is the identity only when the check is a tag test:
            // a builtin value type the slot's declaration baked
            // (`baked_slot_constraint`: the spelling still names the builtin,
            // nothing shadows it) given a value of exactly that type
            // (`my Int $i; $i = $i + 1`). Anything else -- a class, a
            // subset, a narrow width, a subclass or allomorph value, a `Nil`
            // that resets the slot -- takes the typed branch.
            DeclaredConstraint::NonNative => {
                return self
                    .baked_slot_constraint(code, idx)
                    .is_some_and(|tc| builtin_value_type_exact(&tc, value));
            }
            DeclaredConstraint::Untyped => return true,
            DeclaredConstraint::Unrecorded
            | DeclaredConstraint::Declared
            | DeclaredConstraint::Conflicting => {}
        }
        let name = &code.locals[idx];
        let name_sym = code.locals_sym.get(idx).copied();
        let declared = if code.declares_slot(idx) {
            self.own_var_type_constraint_value_sym(name_sym.unwrap_or_else(|| Symbol::intern(name)))
        } else {
            self.var_type_constraint_value_for(name, name_sym)
        };
        let Some(declared) = declared else {
            // The per-name latch is a "maybe": no constraint is actually
            // registered, so there is nothing for the typed branch to do.
            return true;
        };
        let ValueView::Str(constraint) = declared.view() else {
            return false;
        };
        matches!(
            (constraint.as_str(), value.view()),
            ("int" | "int64", ValueView::Int(_))
                | ("str", ValueView::Str(_))
                | ("num" | "num64", ValueView::Num(_))
        )
    }

    pub(super) fn exec_set_local_scalar_fast(&mut self, code: &CompiledCode, idx: u32) -> bool {
        self.set_local_scalar_fast_impl::<false>(code, idx as usize)
    }

    /// [`Self::exec_set_local_scalar_fast`] for a slot whose static facts a
    /// [`LeanStoreSlot`] settled when the JIT compiled the store: the same
    /// decisions in the same order, minus the terms those facts answer, all
    /// inlined into the JIT's `set_local_lean` shim (#19537).
    // Cost: O(1).
    #[cfg(feature = "jit")]
    #[inline(always)]
    pub(super) fn exec_set_local_scalar_lean(&mut self, code: &CompiledCode, idx: usize) -> bool {
        debug_assert!(LeanStoreSlot::of(code, idx).is_some());
        self.set_local_scalar_fast_impl::<true>(code, idx)
    }

    // Cost: O(1).
    #[inline(always)]
    fn set_local_scalar_fast_impl<const LEAN: bool>(
        &mut self,
        code: &CompiledCode,
        idx: usize,
    ) -> bool {
        // The slot's name, the pending store flavours, and every metadata lane
        // the full path would consult — see
        // `set_local_scalar_fast_metadata_clear`, which owns that list so the
        // in-place `~=` append can ask exactly the same question. The typed
        // term is split out (`slot_type_constraint_possible`) and answered
        // below against the incoming value instead.
        if !self.metadata_clear_except_type_impl::<LEAN>(code, idx) {
            return false;
        }
        // A native `int` slot stores an Int-valued enum (`Order::More` from a
        // `cmp`, a `Bool`) as its integer, which is the first thing the typed
        // store (`wrap_native_int_by_constraint`) does too; unboxing it here
        // lets `my int $cmp; $cmp = by($a, $b)` take this lane. A value the
        // lane then declines reaches the typed store already unboxed, which
        // the store would have produced anyway.
        if !LEAN
            && matches!(
                code.declared_constraint(idx),
                crate::binding_desc::DeclaredConstraint::NativeInt
            )
            && let Some(top) = self.stack.last_mut()
            && matches!(top.view(), ValueView::Bool(_) | ValueView::Enum { .. })
        {
            let v = std::mem::replace(top, Value::NIL);
            *top = crate::native_values::unbox_enum_to_native_int(v);
        }
        // The incoming value is an ordinary scalar — nothing to unwrap, reify,
        // decontainerize or record — and the slot holds one too, so the store
        // replaces it rather than writing *through* a cell, Proxy or phantom
        // hash entry. Both are pure tag probes: a `view()` here would force a
        // lazy `Match`.
        if !self
            .stack
            .last()
            .is_some_and(Value::is_plain_scalar_store_payload)
            || !self.locals[idx].is_plain_scalar_store_slot()
        {
            return false;
        }
        // A declared type constraint is only allowed through when the typed
        // branch would not change the value — see
        // `native_typed_store_is_identity`. Asked here, before the commit
        // point, because it needs the value still on the stack.
        if !LEAN && slot_type_constraint_possible(code, idx) {
            let Some(v) = self.stack.last() else {
                return false;
            };
            // Two shared borrows of `self`; the commit below takes `&mut self`
            // only after both have ended.
            if !self.native_typed_store_is_identity(code, idx, v) {
                return false;
            }
        }
        // The one probe the full path would run anyway: a shared cell or Proxy
        // parked in THIS frame's env overlay under this name, which the slot
        // adopts and then writes through. Rare, but not latched by any flag, so
        // it is asked for real -- of the frame's own overlay, as the `GetLocal`
        // read asks it (`local_cell_adoption_target`, ADR-0097 §15): a slot is
        // this frame's own variable, and a same-named container in a CALLER's
        // tier is another variable. Asking the whole chain made the question
        // cost the length of the chain (every name a loaded module puts in
        // scope) on each scalar store, to decline a fast path for a caller's
        // container the store must not touch anyway (#7817).
        let name = &code.locals[idx];
        let name_sym = code.locals_sym.get(idx).copied();
        let overlay_hit = match name_sym {
            Some(sym) => self.env().overlay_get_sym(sym),
            None => self.env().overlay_get(name),
        };
        if overlay_hit.is_some_and(|v| v.is_container_ref() || v.is_proxy_value()) {
            return false;
        }
        // -- committed: from here the store cannot fall back --
        let v = self.stack.pop().unwrap_or(Value::NIL);
        // The two value-shaping steps that survive: a re-store of the same
        // backing array keeps its kind (the hyper-func-op writeback), everything
        // else gets the `$` container's itemization. The name half of
        // `itemize_scalar_store` is settled by `simple_scalar_locals`.
        // An `Int`/`Str`/... is kept as is by both steps; a tag probe settles
        // that without the two `view()` matches.
        // A plain object is kept too (#8880: `$t = $o.m()` stored one through
        // both probes, ~150 instructions).
        let val = if v.is_inert_scalar_store_payload()
            || v.is_inert_instance_store_payload()
            || crate::vm::vm_run_loop::is_identity_scalar_restore(&self.locals[idx], &v)
        {
            v
        } else {
            Self::itemize_scalar_store_value(v)
        };
        // `(B)` per-store env-write, verbatim from the full path: a
        // slot-authoritative plain lexical skips its env mirror. The `is_bind` /
        // `is_constant` / term-symbol terms of that condition are all settled
        // above, so only the two live tests remain. Only a mirrored store
        // needs a second handle on the value.
        if (!LEAN && code.needs_env_sync.get(idx).copied().unwrap_or(true))
            || code.mirrors_all_params()
        {
            self.locals[idx] = val.clone();
            self.set_env_plain_lexical(&code.locals[idx], name_sym, val);
        } else {
            self.locals[idx] = val;
        }
        true
    }

    pub(super) fn exec_set_local_op(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> Result<(), RuntimeError> {
        // The hot `$x = <scalar>` store, decided before anything else so it
        // pays for none of the cascade below, nor for the two wrapper levels.
        // Taking it first changes nothing they would do: it declines whenever
        // a declaration is pending (`store_flags_clear` covers `vardecl`), and
        // both `mainline_capture_at` and the hoisted-cell branch answer only
        // for a declaration. A decline commits nothing, so the general path
        // below runs as if it had not been asked.
        if self.exec_set_local_scalar_fast(code, idx) {
            return Ok(());
        }
        // The same store into a slot holding its variable's own cell (a
        // `state $x`, a captured scalar): written through the cell, as the
        // cascade's write-through branch does (`vm_cell_scalar_store.rs`).
        if self.exec_set_local_cell_scalar_fast(code, idx)? {
            return Ok(());
        }
        // Either store of what a call returned as a container (`$r = f($i)`,
        // where a closure of `f` captured the parameter it returns).
        if self.exec_set_local_from_cell_fast(code, idx)? {
            return Ok(());
        }
        if let Some(captured) = self.mainline_capture_at(code, idx as usize) {
            self.exec_set_local_op_hoisted(code, idx)?;
            self.follow_mainline_redeclaration(code, idx as usize, captured);
            return Ok(());
        }
        if let Some(captured) = self.self_captured_term_cell(code, idx as usize) {
            self.exec_set_local_op_hoisted(code, idx)?;
            self.settle_self_captured_term(idx as usize, &captured);
            return Ok(());
        }
        self.exec_set_local_op_hoisted(code, idx)
    }

    /// `$x = <cell>` of a cell holding an inert value: the value is read out
    /// first, as the general store does, and the two scalar lanes store it.
    /// Declines (`false`, the operand as it was) when neither takes it.
    // Cost: O(1).
    fn exec_set_local_from_cell_fast(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> Result<bool, RuntimeError> {
        let Some(top) = self.stack.last_mut().filter(|v| v.is_container_ref()) else {
            return Ok(false);
        };
        if !self.mark_ctx.store_flags_clear() {
            return Ok(false);
        }
        let held = top.deref_container();
        if !(held.is_inert_scalar_store_payload() || held.is_inert_instance_store_payload()) {
            return Ok(false);
        }
        let cell = std::mem::replace(top, held);
        if self.exec_set_local_scalar_fast(code, idx)
            || self.exec_set_local_cell_scalar_fast(code, idx)?
        {
            return Ok(true);
        }
        if let Some(top) = self.stack.last_mut() {
            *top = cell;
        }
        Ok(false)
    }

    fn exec_set_local_op_hoisted(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> Result<(), RuntimeError> {
        // A declaration whose slot holds the cell a hoisted sub seeded for it
        // (#9911, `vm_hoist_capture_cells.rs`): the store replaces the slot,
        // then the value moves into that cell.
        if !self.lexicals.hoist_pending_cells.is_empty()
            && self.vardecl_context().get()
            && let Some(mut pending) = self.take_hoist_pending_cell(idx as usize)
        {
            // A `:=` declaration binds the slot to another container (a
            // Proxy, a capture's value): there is no value to move into the
            // cell.
            let is_bind = self.bind_context().get()
                || self.scalar_bind_context().get()
                || matches!(
                    self.stack.last().map(Value::view),
                    Some(ValueView::VarRef { .. })
                );
            // `f(); my $x; sub f { $x = 4 }`: a declaration without an
            // initializer keeps what the sub stored (#23696).
            let constant = self.constant_context().get();
            let early = (!is_bind && !self.explicit_initializer_context().get())
                .then(|| pending.take_early())
                .flatten();
            self.exec_set_local_op_body(code, idx)?;
            self.adopt_hoist_pending_cell(code, idx as usize, pending, is_bind);
            let held = &self.locals[idx as usize];
            if let ValueView::ContainerRef(cell) = held.view() {
                if constant {
                    cell.set_binding_decision(Some(crate::ast::ReadonlyKind::Immutable));
                } else {
                    self.decide_captured_cell(&code.locals[idx as usize], held);
                }
            }
            if let Some(early) = early
                && let Some(ValueView::ContainerRef(cell)) =
                    self.locals.get(idx as usize).map(Value::view)
            {
                Value::store_through_cell(&cell, &early);
            }
            return Ok(());
        }
        self.exec_set_local_op_body(code, idx)
    }

    fn exec_set_local_op_body(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> Result<(), RuntimeError> {
        // The hot `$x = <scalar>` store was already asked by
        // `exec_set_local_op`, the only way here.
        //
        // An inert scalar stored to a private scalar attribute
        // (`$!x = <scalar>`), see `vm_attr_store_lane`.
        if self.exec_set_local_attr_fast(code, idx) {
            return Ok(());
        }
        // The bind of one to a value or an element (`$!x := $param`), see
        // `vm_attr_bind_lane`.
        if self.exec_set_local_attr_bind_fast(code, idx) {
            return Ok(());
        }
        // A list stored to an untyped private array attribute (`@!x = ...`),
        // see `vm_attr_array_store_lane`.
        if self.exec_set_local_attr_array_fast(code, idx)? {
            return Ok(());
        }
        // `@x = <list>` of an untyped lexical, see `vm_array_reassign_lane`.
        if self.exec_set_local_array_reassign_fast(code, idx)? {
            return Ok(());
        }
        // The same for a plain `my $x = <scalar>` declaration whose slot is its
        // variable's only home (see `exec_set_local_decl_fast`).
        if self.exec_set_local_decl_fast(code, idx) {
            return Ok(());
        }
        // A plain `my @x = <list>` declaration whose slot is its variable's
        // only home (see `vm_decl_array_lane`).
        if self.exec_set_local_decl_array_fast(code, idx)? {
            return Ok(());
        }
        // `my $x = <scalar>` shared with a closure, `my $*x = <scalar>` and
        // `my &f = <Sub>` in a routine (see `vm_decl_mirrored_lane`).
        if self.exec_set_local_decl_captured_fast(code, idx)
            || self.exec_set_local_decl_dynamic_fast(code, idx)
            || self.exec_set_local_decl_code_fast(code, idx)
        {
            return Ok(());
        }
        // And `my %h = <pairs>` (see `vm_decl_hash_lane`).
        if self.exec_set_local_decl_hash_fast(code, idx) {
            return Ok(());
        }
        // The same for a `$` scalar's `my $x := <value>` declaration (see
        // `exec_set_local_bind_decl_fast`).
        if self.exec_set_local_bind_decl_fast(code, idx) {
            return Ok(());
        }
        // And the temporary a call's result is bound to (see
        // `exec_set_local_bind_result_fast`).
        if self.exec_set_local_bind_result_fast(code, idx) {
            return Ok(());
        }
        // And `my $x := $y` between two such slots (see
        // `exec_set_local_bind_decl_var_fast`).
        if self.exec_set_local_bind_decl_var_fast(code, idx) {
            return Ok(());
        }
        // And `my @b := @a` (see `vm_bind_decl_aggregate_lane`).
        if self.exec_set_local_bind_decl_aggregate_fast(code, idx) {
            return Ok(());
        }
        // And `my $x := @a[EXPR]` whose subscript ran on its own ops (see
        // `exec_set_local_bind_decl_elem_fast`).
        if self.exec_set_local_bind_decl_elem_fast(code, idx) {
            return Ok(());
        }
        // A re-assignment to a tied container (`my %h is Foo; %h = ...`, Foo
        // `does Associative`/`Positional`) routes through the class's `STORE`,
        // preserving the tied instance, instead of overwriting the slot with a
        // plain Hash/Array. Gated on `!vardecl_context` so a fresh declaration
        // (`my %h = ...`) is untouched.
        if !self.vardecl_context().get()
            && !self.bind_context().get()
            && !self.rebind_context().get()
            && let Some(()) = self.maybe_tied_store_reassign(code, idx as usize)?
        {
            // The store is made: its marks must not reach the next one
            // (`b = 5,6; my $r = b` kept `$r` bare, #25249).
            let _ = self.mark_ctx.consume_for_store();
            return Ok(());
        }
        // Declaration-site boxing: a scalar local that some nested code needs
        // as a shared `ContainerRef` cell from its declaration on becomes one
        // here, so the owner's slot reads and the nested code's accesses alias
        // one cell (docs/captured-outer-cell-sharing.md). The requests:
        // - `needs_cell_named_sub`: a directly-nested named sub writes it, and
        //   its by-name env writes carry cross-call accumulation (`via(); via()`)
        //   through the cell;
        // - `needs_cell_ref_capture_slots`: a `WrapVarRef` or a free `.VAR` in
        //   nested code captures its container (ADR-0032 D2, ADR-0057 D1), or a
        //   `.VAR` here reflects a slot a closure cell-ifies (ADR-21433 D1);
        // - `needs_cell_captured_containers` and dynamic declarations.
        //
        // `vardecl_context` is consumed inside the inner handler, so snapshot it
        // here. Gated on a non-empty request set, so ordinary code (e.g. `fib`)
        // pays nothing. Such a captured local is `needs_env_sync` (non-simple),
        // so the boxing must wrap BOTH the fast and slow inner paths — hence it
        // lives here, not inside one branch. Deliberately NOT keyed on the
        // closure-driven `needs_cell_locals`: closures are boxed at their
        // creation op, and since same-named `my` locals of sibling blocks share
        // one slot, boxing that whole set here would over-box unrelated locals
        // and break e.g. `let`-restore in a sibling block.
        let box_decl = self.vardecl_context().get()
            && (!code.needs_cell_named_sub.is_empty()
                || !code.needs_cell_ref_capture_slots.is_empty()
                || !code.needs_cell_captured_containers.is_empty()
                || !code.dynamic_declared_sym.is_empty());
        // An `our sub` declared in a bare block captures this local but outlives the
        // block (it lives in the package registry, with no closure env). Box the
        // local AND persist the cell so a call after the block reads the live value.
        let box_decl_our =
            self.vardecl_context().get() && !code.needs_cell_escaping_our_sub.is_empty();
        // A DECLARATION must not reverse-sync its slot out to an `our` package
        // variable: a `my`/`state` is a fresh lexical (and same-named locals
        // share one slot, so a mainline `my $x` reaches the slot an in-file
        // `module M { our $x }` linked), while an `our` declaration publishes
        // itself explicitly right after this store. `vardecl_context` is
        // consumed inside the inner handler, so snapshot it here.
        let is_vardecl = self.vardecl_context().get();
        // A `:=` declaration seats the SOURCE's container in the slot; boxing
        // must not name that container after this alias (rakudo first-name-wins
        // keeps the source's name, ADR-21433).
        let decl_is_bind =
            is_vardecl && (self.bind_context().get() || self.scalar_bind_context().get());
        // A `:=` declaration decides its own readonly state inside the inner
        // handler (an immutable bind marks it, a container bind aliases a
        // binding decided elsewhere), so only a plain `=` declaration is a
        // fresh writable binding this frame can decide for (#11165). Snapshot
        // the bind flags before the inner handler consumes them.
        let decl_is_plain_store = is_vardecl
            && !self.bind_context().get()
            && !self.scalar_bind_context().get()
            && !self.rebind_context().get()
            && !matches!(
                self.stack.last().map(Value::view),
                Some(ValueView::VarRef { .. })
            );
        // Container-descriptor naming (`@kh.VAR.name`): a plain `my @x`/`my %h`
        // declaration stamps the variable name into the fresh container below,
        // after the store. A `:=` bind keeps the bound container's original
        // name (rakudo first-name-wins), so detect the bind shape up front —
        // the flags are consumed inside the inner handler.
        let stamp_decl_name = self.vardecl_context().get()
            && !self.bind_context().get()
            && !self.scalar_bind_context().get()
            && !matches!(
                self.stack.last().map(Value::view),
                Some(ValueView::VarRef { .. })
            )
            && code.locals.get(idx as usize).is_some_and(|n| {
                (n.starts_with('@') || n.starts_with('%'))
                    && !n[1..].starts_with(['!', '.'])
                    && !crate::runtime::utils::has_anon_marker(n)
            });
        // A rebind of a lexical a closure captured through a binding cell
        // (#9237): note the cell before the store replaces the slot, so the new
        // binding can be seated back inside it. See `binding_cell_of`.
        let binding_cell = if !code.rebound_slots.is_empty()
            && self.rebind_context().get()
            && !self.vardecl_context().get()
            && code.rebound_slots.contains(&idx)
        {
            self.locals
                .get(idx as usize)
                .and_then(Self::binding_cell_of)
        } else {
            None
        };
        if !self.rw_param_rebinds.is_empty() && self.rebind_context().get() && !is_vardecl {
            self.note_rw_param_rebind(idx);
        }
        let attr_bind_kind = (self.rebind_context().get()
            && code.locals[idx as usize].starts_with('!'))
        .then(|| self.attr_bind_source_kind());
        let left_cell = attr_bind_kind
            .is_some()
            .then(|| self.leave_bound_attr_cell(code, idx as usize));
        // The store marks what it binds readonly ahead of its type check.
        let rebound_mark = (self.rebind_context().get() && !is_vardecl)
            .then(|| code.locals_sym.get(idx as usize))
            .flatten()
            .map(|&sym| {
                let sym = if code.locals[idx as usize].starts_with('&') {
                    sym
                } else {
                    sigilless_or_code_sym(sym)
                };
                (sym, self.lexicals.readonly_kind_sym(sym))
            });
        let r = self.exec_set_local_op_inner(code, idx);
        if r.is_ok()
            && rebound_mark.is_some()
            && let Some(&sym) = code.locals_sym.get(idx as usize)
        {
            crate::runtime::note_rebound_scalar(sym);
        }
        if r.is_err() {
            if let Some(left) = left_cell {
                self.return_to_bound_attr_cell(idx as usize, left);
            }
            // A refused bind leaves the variable as assignable as it was.
            match rebound_mark {
                Some((sym, Some(kind))) => self.lexicals.mark_readonly_sym_with(sym, kind),
                Some((sym, None)) => self.lexicals.unmark_readonly_sym(sym),
                None => {}
            }
        }
        if r.is_ok()
            && let Some(cell) = binding_cell
        {
            self.reseat_binding_cell(code, idx as usize, cell);
        }
        // A self-captured declaration's store: a background consumer of a
        // closure its initializer created was held until now (#9590).
        if is_vardecl
            && !code.self_capture_decl_locals.is_empty()
            && let Some(sym) = code.locals_sym.get(idx as usize)
            && code.self_capture_decl_locals.contains(sym)
        {
            crate::runtime::decl_gate::declared(*sym);
        }
        // Phase 3 Stage 2: write-through scalar attribute writes to the cell.
        if r.is_ok() {
            if stamp_decl_name {
                let name = code.locals[idx as usize].clone();
                if let Some(val) = self.locals.get_mut(idx as usize) {
                    val.stamp_descriptor_name(&name);
                }
            }
            self.sync_our_package_var_from_local(code, idx as usize, is_vardecl);
            self.mirror_attr_local_to_cell(code, idx as usize);
            if let Some(kind) = attr_bind_kind {
                self.seat_attr_bound_to_value(&code.locals[idx as usize], kind);
            }
            // A dynamic variable (`my $*x`) takes a shared cell at its
            // declaration too: a routine it calls writes `$*x` by name, and the
            // write has to reach this frame's variable through the cell rather
            // than land in the callee's own env (ADR-12529 §3, slice 39).
            if box_decl
                && (code.locals_sym.get(idx as usize).is_some_and(|sym| {
                    code.needs_cell_named_sub.contains(sym)
                        || code.dynamic_declared_sym.contains(sym)
                }) || (code.needs_cell_ref_capture_slots.contains(&idx)
                    // A term bound to a value (`given 1 -> \v`) has no container
                    // for the nested code to capture.
                    && !(decl_is_bind
                        && code
                            .locals
                            .get(idx as usize)
                            .is_some_and(|name| {
                                crate::runtime::term_names::term_spelling(name).is_some()
                            }))))
                && !(decl_is_bind
                    && self
                        .locals
                        .get(idx as usize)
                        .is_some_and(Value::is_container_ref))
            {
                self.box_decl_local_cell(code, idx as usize);
                if decl_is_plain_store {
                    self.decide_declared_binding_writable(code, idx as usize);
                }
            }
            // ADR-0055's container lane: an own `@`/`%` an escaping child closure
            // captures and this frame cannot vouch for becomes a shared cell at
            // its DECLARATION, so the closure's binding is distinguishable from a
            // same-named container in whatever frame happens to be calling it.
            // See `CompiledCode::needs_cell_captured_containers` for why the
            // decl site and not the capture site.
            if box_decl
                && code
                    .locals_sym
                    .get(idx as usize)
                    .is_some_and(|sym| code.needs_cell_captured_containers.contains(sym))
            {
                self.box_decl_local_container_cell(code, idx as usize, true);
            }
            if box_decl_our
                && let Some(sym) = code.locals_sym.get(idx as usize)
                && code.needs_cell_escaping_our_sub.contains(sym)
            {
                // Box the captured local into a shared cell so the escaped `our` sub
                // and the owner alias one cell. The PERSIST into
                // `escaped_our_lexical_cells` is deferred to the sub's source-order
                // `RegisterSub` (see `exec_register_sub_op`), NOT done here — same-
                // named `my` locals share one slot, so an unrelated sibling-block
                // `my $a` reaches this same site and must not pollute the persisted
                // map with its value.
                self.box_decl_local_cell_any_sigil(code, idx as usize);
                if decl_is_plain_store {
                    self.decide_declared_binding_writable(code, idx as usize);
                }
            }
        }
        r
    }

    /// Finish a rebind (`$a := X`) of a slot that held the binding cell `cell`
    /// (see `binding_cell_of`): the store just put the new binding in the
    /// slot, so move it INTO the cell and put the cell back. Every closure
    /// that captured the cell then reads the new binding, while a name bound
    /// to the old container (`my $f := $a`) keeps it (#9207).
    fn reseat_binding_cell(
        &mut self,
        code: &CompiledCode,
        idx: usize,
        cell: crate::gc::Gc<crate::value::ContainerCell>,
    ) {
        let Some(new) = self.locals.get(idx).cloned() else {
            return;
        };
        let name = code.locals[idx].clone();
        let scalar = !name.starts_with(['@', '%', '&']);
        // The store just recorded this frame's verdict on the bind in the
        // registry, which is authoritative for the frame's own name.
        let source_kind = if scalar {
            self.lexicals.readonly_kind(&name)
        } else {
            None
        };
        let Some(binding) = seat_in_binding_cell(new, cell, scalar, source_kind) else {
            return;
        };
        // A sigilless term is never bound again: this was its declaration,
        // which code moved ahead of it captured. Hand that code the container
        // itself, as a sub declared after the term gets it.
        let binding = if name.starts_with('\\') {
            let container = innermost_container(binding.clone());
            self.replace_captured_cell(&name, &binding, &container);
            container
        } else {
            binding
        };
        self.locals[idx] = binding.clone();
        self.env_mut().insert(name, binding);
    }

    /// [`Self::reseat_binding_cell`] for a rebind that reached the variable by
    /// NAME: a closure rebinding a captured outer lexical (`{ $a := $b }`)
    /// stores through `SetGlobal` into its own env entry, so move what the
    /// store left there into the binding cell the declaring frame and every
    /// sibling closure share (#9307).
    ///
    /// `source_kind` is the readonly kind of the binding a container rebind
    /// aliases (see [`crate::vm::vm_var_assign_set_local::seat_in_binding_cell`]).
    pub(super) fn reseat_env_binding_cell(
        &mut self,
        name: crate::symbol::Symbol,
        cell: crate::gc::Gc<crate::value::ContainerCell>,
        source_kind: Option<crate::ast::ReadonlyKind>,
    ) {
        let Some(new) = self.env().get_sym(name).cloned() else {
            return;
        };
        let scalar = !name.as_str().starts_with(['@', '%', '&']);
        if let Some(binding) = seat_in_binding_cell(new, cell, scalar, source_kind) {
            self.env_mut().insert_sym(name, binding);
        }
    }

    pub(crate) fn exec_set_local_op_inner(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> Result<(), RuntimeError> {
        let mut seats_bound_decont = false;
        self.exec_set_local_op_store(code, idx, &mut seats_bound_decont)?;
        if seats_bound_decont {
            self.seat_bound_decont_slot(code, idx as usize);
        }
        Ok(())
    }

    /// The store of [`Self::exec_set_local_op_inner`]. Sets
    /// `seats_bound_decont` when the store `:=`-bound a `$` name to a
    /// container that is not a Scalar, whose holder the caller then seats.
    // Cost: O(1) for a plain scalar store; the slow path's cases cost as noted
    // at each.
    /// The declared type of a `:=` bind's source: its own slot's
    /// ([`Self::held_slot_scalar_type`]) when the source is a slot of `code`,
    /// else the by-name record (ADR-21148).
    // Cost: as `held_slot_scalar_type`, or the by-name probe.
    pub(super) fn bind_source_scalar_type(
        &self,
        code: &CompiledCode,
        bind_source_slot: Option<u32>,
        source: &str,
    ) -> Option<String> {
        // The type of a term is checked when it is bound; its container has
        // the type of the variable it belongs to.
        if source.starts_with('\\') {
            return None;
        }
        // A `&` variable holds nothing but code.
        if source.starts_with('&') {
            return self
                .var_type_constraint(source)
                .or_else(|| Some("Callable".to_string()));
        }
        match crate::vm::vm_local_cell_adoption::bind_source_local_slot(
            code,
            bind_source_slot,
            source,
        ) {
            Some(slot) => self.held_slot_scalar_type(code, slot, source),
            None => self.var_type_constraint(source),
        }
    }

    /// The by-name mirror of a `:=` to slot `idx`. The variable of a block that
    /// hides one of an enclosing routine is bound for itself: its name reaches
    /// the outer variable's cell where the running sub captured that one.
    // Cost: as `set_env_with_main_alias`.
    pub(super) fn mirror_bound_slot(
        &mut self,
        code: &CompiledCode,
        idx: usize,
        name: &str,
        value: Value,
    ) {
        if crate::env_key_names::is_plain_code_lexical_name(name)
            && code.declares_slot(idx)
            && self.in_eval_unit_code()
        {
            self.set_env_plain_lexical(name, code.locals_sym.get(idx).copied(), value);
        } else if self.binds_own_slot(code, idx) {
            self.set_env_routine_own_for(name, code.locals_sym.get(idx).copied(), value);
        } else {
            self.set_env_with_main_alias(name, value);
        }
    }

    fn exec_set_local_op_store(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        seats_bound_decont: &mut bool,
    ) -> Result<(), RuntimeError> {
        let idx = idx as usize;
        let raw_popped = self.stack.pop().unwrap_or(Value::NIL);
        // Check if we're trying to write to a private instance attribute (!attr)
        // when self is a type object (not an instance). Raku says this should die.
        let local_name = &code.locals[idx];
        // The key type of the object hash the slot holds, read before the
        // declaration bookkeeping below can clear the slot: it travels on the
        // hash, and the assigned contents take it over (#21148).
        let old_hash_key_type = if local_name.starts_with('%') {
            crate::runtime::hash_key_type_of(&self.locals[idx])
        } else {
            None
        };
        if local_name.starts_with('!')
            && local_name.len() > 1
            && let Some(self_val) = self.get_env_self()
            // Read through a ContainerRef: `$outer := self` rewrites the frame's
            // `self` into the bind's shared cell, but it still holds the instance.
            && !self_val.with_deref(|v| {
                // A plain instance answers from its tag (ADR-22594).
                v.is_instance_view_value()
                    || matches!(
                    v.view(),
                    ValueView::Instance { .. }
                        | ValueView::Mixin(..)
                        | ValueView::Proxy {
                            subclass: Some(_),
                            ..
                        }
                ) && !is_mixed_in_type_object(v)
            })
        {
            // The marks of this store are not the next one's.
            let marks = self.mark_ctx.consume_for_store();
            if let Some(refusal) = attribute_refusal(&self_val, marks.bind() || marks.rebind()) {
                return Err(refusal);
            }
            // self is a type object - determine class name for error message
            let class_name = match self_val.view() {
                ValueView::Package(sym) => sym.to_string(),
                _ => crate::value::what_type_name(&self_val),
            };
            return Err(RuntimeError::attributes_of_type_object(&class_name));
        }
        // The compiler's own resolution of a `:=` bind source (see
        // `bind_source_is_own_frame_lexical`), kept before the wrapper is
        // stripped.
        let bind_source_slot = raw_popped.varref_slot();
        let (mut raw_popped, mut bind_source) =
            crate::vm::vm_var_assign_typed::extract_varref_binding(raw_popped);
        // Read the whole mark-context flag word once and clear every member a
        // store consumes in the same store (`consume_for_store`) -- the flags
        // are packed (`crate::runtime::mark_context`), so this is one load and
        // one store where it used to be eight `get`s and eight `set(false)`s.
        let marks = self.mark_ctx.consume_for_store();
        let is_bind = marks.bind() || bind_source.is_some();
        let is_rebind = marks.rebind();
        // `$a := $ = 4` binds the anonymous container itself: its name means
        // nothing in another frame that captures `$a`.
        if let Some(source) = bind_source
            .as_deref()
            .filter(|source| source.starts_with("__ANON_STATE"))
        {
            raw_popped = match bind_source_slot.and_then(|s| self.locals.get_mut(s as usize)) {
                Some(held) => {
                    if !held.is_container_ref() {
                        *held = std::mem::replace(held, Value::NIL).into_container_ref();
                    }
                    held.clone()
                }
                None => self.anon_state_cell(source, raw_popped),
            };
            bind_source = None;
        }
        // `my $x := $_` in a `.map` block binds the element's container.
        if (marks.bind() || marks.scalar_bind())
            && bind_source.as_deref() == Some("_")
            && let Some(cell) = self.capture_topic_element(code, &raw_popped)
        {
            raw_popped = cell;
        }
        // An `@`/`%` variable is bound to the object itself, never to the item a
        // scalar holds it as (`my @z := $x` of an `is Array` object).
        if marks.bind() && local_name.starts_with(['@', '%']) {
            raw_popped = raw_popped.into_descalarized();
            // Nor to the container of a hash's element (`$pair.value`).
            if crate::vm::vm_value_binding::cell_holds_item(&raw_popped) {
                raw_popped = raw_popped.deitemize_for_sigil_bind();
            }
        }
        let topic_rebind_source_kind =
            if is_rebind && local_name == "_" && self.topic_state.given_topic_depth > 0 {
                bind_source
                    .as_deref()
                    .and_then(|source| self.source_readonly_kind(source))
            } else {
                None
            };
        let is_constant = marks.constant();
        if is_constant {
            // An enclosing variable of the name is another one, whose cell the
            // stores of the constant must not go through (#25706).
            self.drop_outlived_env_cell(code, idx);
        }
        let has_explicit_initializer = marks.explicit_initializer();
        let is_vardecl = marks.vardecl();
        // The declaration's `TypeCheck` already matched this value.
        let decl_typechecked = is_vardecl && marks.decl_typechecked();
        let is_shaped_decl = marks.shaped_decl();
        let scalar_bind = marks.scalar_bind();
        let param_raw_bind = marks.param_raw_bind();
        let array_share = marks.array_share();
        // `my $x := @a[$i]` names no source variable (see the helper).
        if crate::vm::vm_scalar_index_bind::scalar_index_bind_names_no_source(
            scalar_bind,
            &raw_popped,
            &bind_source,
        ) {
            bind_source = None;
        }
        if code.locals[idx].starts_with('@')
            && !is_bind
            && !is_shaped_decl
            && self.locals[idx]
                .with_deref(crate::runtime::utils::shaped_array_shape)
                .is_some()
        {
            raw_popped = crate::vm::vm_var_assign_ops::shaped_store_source(raw_popped)?;
        }
        // ADR-0040's store boundary, Proxy half: `=` reads its RHS in value
        // context, so a `Proxy` assigned INTO a container is FETCHed and the
        // plain value is what lands. Every bind flavour is exempt — `:=`
        // installs the Proxy itself, which is what makes `$p = 1` fire `STORE`.
        // See `Interpreter::fetch_proxy_for_store`.
        // A sigilless name (`my \x = $p`, a method's raw `\SELF:` invocant)
        // binds whatever it is given: it has no container to store into, so a
        // Proxy is not FETCHed here (#21467) -- a later read of the name does.
        let sigilless = local_name.starts_with('\\');
        if !is_bind && !is_rebind && !scalar_bind && !param_raw_bind && !sigilless {
            // `my $v = $q.VAR` keeps the Proxy object as a value (#15893).
            raw_popped = self.fetch_proxy_for_scalar_store(raw_popped)?;
            // Other threads may restructure the source (ADR-0068).
            if local_name.starts_with('@') && !is_constant {
                raw_popped = crate::value::container_read::assigned_list(raw_popped);
            }
        }
        // A `Seq.new($iterator)` stores its iterator deferred (empty backing vec).
        // Assigning it to an `@`/`%` container reifies the Seq (raku list
        // semantics), so pull every element from the iterator first — the array/
        // hash coercion below (`value_to_list`/`build_hash_from_items`) reads the
        // items directly and would otherwise store nothing. A `$` scalar target
        // keeps the Seq lazy, and a `:=` bind must not consume it, so both are
        // excluded. A Seq held elsewhere too is consumed by the store.
        if !is_bind
            && !is_rebind
            && let Some(sigil @ ('@' | '%')) = code.locals[idx].chars().next()
        {
            raw_popped = self.own_seq_for_store(raw_popped, sigil)?;
        }
        if !is_bind
            && !is_rebind
            && let ValueView::Seq(body) = raw_popped.view()
        {
            let name = &code.locals[idx];
            // An itemized Seq is the array's one element, unread.
            if name.starts_with('@') && !body.view().is_item() || name.starts_with('%') {
                // This assignment holds the only reference to the Seq and
                // copies its values out, so a not-yet-run array `.grep` need
                // not alias its matches to the source's slots.
                crate::value::SeqBody::drop_grep_aliasing_if_unshared(&body);
                if name.starts_with('%') {
                    crate::value::SeqBody::copy_pair_values_if_unshared(&body);
                }
                // A Seq over a lazy user iterator stays a lazy array.
                let lazy_array = if name.starts_with('@') && body.needs_touch() {
                    self.lazy_array_from_seq(&body)?
                } else {
                    None
                };
                if let Some(lazy_array) = lazy_array {
                    raw_popped = lazy_array;
                } else if body.needs_touch() {
                    let body = std::sync::Arc::clone(&body);
                    self.pull_stored_seq(&raw_popped, &body)?;
                    // `body` is shared by `raw_popped` (both alias the same
                    // `Arc<SeqBody>`), so the in-place reify above already
                    // updated it — no rebuild needed.
                }
            }
        }
        // The `gather`/`take` coroutine machinery still represents a lazy
        // sequence as `ValueView::LazyList` (docs/adr/0034's `Seq`/`SeqBody`
        // split has not yet subsumed it) rather than `ValueView::Seq`, so it
        // needs its own value-level `itemized` flag, the counterpart of a
        // `Seq` handle's `ItemSeq` view (ADR-21448): the flag travels by
        // replacing the stored value with a tagged clone, same pattern as
        // `.cache`'s `with_cached_no_sink`.
        if !is_bind
            && !is_rebind
            && !scalar_bind
            && let ValueView::LazyList(list) = raw_popped.view()
            && !list.is_itemized()
        {
            let name = &code.locals[idx];
            if !name.starts_with('@') && !name.starts_with('%') && !name.starts_with('&') {
                raw_popped = Value::lazy_list(crate::gc::Gc::new(list.with_itemized()));
            }
        }
        // Slice 2a/2b: `$scalar = @arr` / `$scalar = %hash` / chained `$r = $q`
        // promotes the source container to a shared `ContainerRef` cell (raku
        // reference semantics). Handled before the decont marker and fast/slow
        // split because the scalar is itemized (NOT a `:=` decont alias) and needs
        // replace-on-reassign semantics distinct from `:=` write-through. Only
        // shares when the source value deref's to an Array/Hash, so a plain
        // `$x = $y` (scalar source) stays a copy.
        let array_share_source = self.array_share_source().take();
        if array_share
            && let Some(src) = array_share_source
            && raw_popped
                .with_deref(|v| matches!(v.view(), ValueView::Array(..) | ValueView::Hash(_)))
        {
            let name = &code.locals[idx];
            if !name.starts_with('@')
                && !name.starts_with('%')
                && !name.starts_with('&')
                && (is_constant || self.share_store_keeps_value(code, idx, &raw_popped)?)
            {
                // This fast path returns before the declaration bookkeeping
                // below. A same-named fresh `my $x = %source` can enter with
                // the previous scope's captured cell already in its slot and
                // env; treating that as the scalar's own holder writes the
                // itemized share into the outer capture. Mirror the cell reset
                // that the regular declaration path performs before storing.
                if is_vardecl {
                    let self_captured_decl = !code.self_capture_decl_locals.is_empty()
                        && code
                            .locals_sym
                            .get(idx)
                            .is_some_and(|sym| code.self_capture_decl_locals.contains(sym));
                    if !self_captured_decl
                        && let Some(sym) = code.locals_sym.get(idx).copied()
                        && matches!(
                            self.env().get_sym(sym).map(Value::view),
                            Some(
                                ValueView::ContainerRef(_)
                                    | ValueView::Proxy { .. }
                                    | ValueView::HashEntryRef { .. }
                            )
                        )
                    {
                        if self
                            .lexicals
                            .our_scalar_cell_names
                            .contains(&code.locals[idx])
                        {
                            self.env_mut().remove_sym(sym);
                        } else {
                            self.env_mut().insert_sym(sym, Value::NIL);
                        }
                    }
                    let bound_by_sibling_lexical = self
                        .local_bind_pairs
                        .iter()
                        .any(|&(source, _)| source == idx);
                    if !self_captured_decl
                        && !bound_by_sibling_lexical
                        && matches!(
                            self.locals[idx].view(),
                            ValueView::ContainerRef(_) | ValueView::HashEntryRef { .. }
                        )
                    {
                        self.locals[idx] = Value::NIL;
                    }
                }
                return self.array_share_assign(code, idx, raw_popped, src, is_constant);
            }
        }
        // Plain `=` assignment stores a VALUE. A bare `ContainerRef` reaching an
        // assignment target is an lvalue return that nothing decontainerized on
        // the way (`my $c = f()` where `f` is `is rw` / ends in `return-rw`):
        // storing the cell itself would silently alias the routine's source, so
        // `$c = 99` would write it. Raku copies there — only `:=` (and rw
        // parameter binding, which never reaches this op) keeps the container.
        // A deferred `HashEntryRef` (the tail of `sub f is rw { %h<a><b> }`
        // for a key that does not exist yet) is the same lvalue return and
        // reads as the entry's current value.
        //
        // Every other producer of a `ContainerRef` already deconts at its read
        // chokepoint (`GetLocal`'s `into_deref`, `resolve_array_entry`, ...), so
        // this only ever fires for a value that came straight off a call. The
        // `array_share` promotion above has already returned, and `:=`/rebind/
        // `constant`/raw-param binds are excluded by the guard.
        if !is_bind
            && !is_rebind
            && !is_constant
            && !param_raw_bind
            && !scalar_bind
            && (raw_popped.is_container_ref()
                || matches!(raw_popped.view(), ValueView::HashEntryRef { .. }))
        {
            raw_popped = raw_popped.deref_container();
        }
        // A `$` scalar bound (`:=`) to a container that is not a Scalar keeps
        // that fact on its binding's holder word, seated by the caller once
        // this store has settled the slot (`seat_bound_decont_slot`, ADR-0097
        // §19). A plain assignment stores its own word, which replaces it.
        {
            let name = &code.locals[idx];
            let binds = scalar_bind || is_bind;
            if binds && name.starts_with('!') {
                self.note_bound_private_attr(name, &raw_popped);
            }
            *seats_bound_decont = binds
                && crate::vm::vm_bound_decont::name_takes_bound_decont_holder(name)
                && self.binds_without_scalar(&raw_popped);
            // `$!attr := $var` seats the variable's own container, so the
            // attribute stays a writable one (`nqp::isrwcont`) although the
            // stack carries only its value.
            if is_bind && name.starts_with('!') {
                self.note_bound_private_attr_source(name, bind_source.as_deref());
            }
        }
        // A scalar `:=` bound to a plain immutable VALUE with no named source
        // (`my $r := $obj.ro-attr` — a non-rw accessor result) is bound to that
        // value itself, not a container: a later `$r = v` is "Cannot assign to
        // an immutable value" in raku. Literal binds (`my $x := 5`) get this
        // from the parser's MarkReadonly too; this covers the runtime-only
        // cases.
        // Deliberately an ALLOWLIST of pure immutable scalar kinds: anything
        // container-like or writable-through (ContainerRef, Proxy STORE,
        // HashEntryRef deferred binds, `is raw` results, ...) must stay
        // writable, and an overlooked kind here turns into a hard runtime
        // error, so the conservative direction is to mark less.
        //
        // Only the *decision* is made here; the marking itself is applied
        // AFTER the declaration bookkeeping below, which now unconditionally
        // clears any stale readonly marking left by an earlier same-named
        // binding (see the `unmark_readonly` call in the `is_vardecl` block).
        //
        // A `__mutsu_bind_index_ref_N` wrapper (`compile_call_arg`'s per-site
        // tag for `my $x := <subscript>`) is NOT a named source: it denotes
        // nothing of its own, so the value under it is the oracle — the same
        // rule `OpCode::MarkSigillessBindSource` states for the sigilless
        // spelling. Without this, an immutable `List` element
        // (`my $x := (5, 6)[0]`, whose promotion `IndexAutovivifyLazyTerminal
        // { raw_list_elem: true }` now declines) would look like a named bind.
        let synthetic_index_source = bind_source
            .as_deref()
            .is_some_and(|n| n.starts_with("__mutsu_bind_index_ref_"));
        let unnamed_bind_source = bind_source.is_none() || synthetic_index_source;
        // An itemized aggregate (`$(%h)`, `(1, 2).item`) sits in a readonly
        // Scalar of its own; it is none of the container-less shapes below.
        let bind_marks_itemized_scalar = is_vardecl
            && scalar_bind
            && unnamed_bind_source
            && crate::vm::vm_value_binding::bind_source_is_itemized_aggregate(&raw_popped);
        let bind_marks_immutable = scalar_bind
            && unnamed_bind_source
            && !bind_marks_itemized_scalar
            && crate::vm::vm_value_binding::bind_source_has_no_container(&raw_popped);
        // The same container-less shape, but for a TYPE OBJECT source — see
        // `bind_source_is_type_object` for why it needs its own kind rather
        // than folding into `bind_marks_immutable`.
        let bind_marks_type_object = scalar_bind
            && (bind_source.is_none() || synthetic_index_source)
            && crate::vm::vm_value_binding::bind_source_is_type_object(&raw_popped);
        // The other half of rakudo's rule: `$x = v` needs `$x` bound to a
        // SCALAR container, and a `Hash`/`Map`/`Pair`/real `Array` is not one
        // even though each is mutable through its own interface
        // (immutable-lvalues-that-mutsu-still-lets-you-assign-to (#7556)
        // section C). Two source shapes reach it: an unnamed container value
        // (`my $x := [1,2,3]`, `{a=>1}`, `Map.new(...)`, `(a => 1)`), and a
        // NAMED `@`/`%` source (`my $x := @a`), which the immutability test
        // above excludes outright because a named bind denotes another
        // variable. Restricted to a DECLARATION: a parameter bind reaches this
        // same store, and an `is raw` / `\x` parameter bound to an array must
        // stay assignable. A statement-level rebind (`$x := f(@a)`) marks it
        // just as the declaration `my $x := f(@a)` does.
        let bind_marks_non_scalar_container = (is_vardecl || is_rebind)
            && scalar_bind
            && ((unnamed_bind_source
                && !bind_marks_itemized_scalar
                && crate::vm::vm_value_binding::bind_source_is_non_scalar_container(&raw_popped))
                || bind_source.as_deref().is_some_and(|n| {
                    n.starts_with(['@', '%'])
                        // `$y := v` of a `\v` that names a whole Array or Hash.
                        || (n.starts_with('\\')
                            && Self::is_sigilless_assignable_aggregate(&raw_popped))
                }));
        // The kind a binding cell carries for this bind, if it gets one (see
        // the store below).
        let code_var_bind = code.locals[idx].starts_with('&') && bind_marks_immutable;
        let readonly_binding_kind = if !code.locals[idx].starts_with(['@', '%', '&'])
            && crate::vm::vm_value_binding::binding_cell_keeps_value_semantics(&raw_popped)
        {
            if bind_marks_type_object {
                Some(crate::ast::ReadonlyKind::TypeObject)
            } else if bind_marks_immutable {
                Some(crate::ast::ReadonlyKind::Immutable)
            } else {
                None
            }
        } else {
            None
        };
        // A sigilless `\target` bound to a multi-dim slice lvalue distributes a
        // plain whole-value reassignment (`target = values`, e.g. as a sub's
        // bare-statement return value) element-wise through its cells — the
        // `SetLocal` counterpart of the same write-through in
        // `exec_assign_expr_local_op_inner` / `exec_assign_expr_op_inner`.
        // Excluded for a `:=` bind / declaration, which replaces the binding.
        if !is_bind
            && !is_vardecl
            && !is_rebind
            && !scalar_bind
            // Gate before the String/holder clones: only a bound slice
            // distributes.
            && self.locals[idx].is_bound_slice()
        {
            let name = code.locals[idx].clone();
            let holder = self.locals[idx].clone();
            if let Some(res) = self.distribute_bound_multidim_slice(&name, &holder, &raw_popped) {
                res?;
                self.stack.push(raw_popped);
                return Ok(());
            }
        }
        // A redeclaration (`my @a` in a new scope) must not inherit the
        // `is default(...)` trait from an earlier same-named variable,
        // which is looked up by name in the scope. Drop any inherited entry;
        // if the current decl has its own `is default(...)` trait, the
        // trait op will re-set it immediately after.
        if is_vardecl {
            let name = &code.locals[idx];
            self.clear_var_default(name);
            // Clear any sigilless-readonly flag inherited from an outer
            // scope (e.g. a for-loop `\result` shouldn't block `my $result`
            // in a called sub). Same latch: the `__mutsu_sigilless_readonly::*`
            // key only exists once the program creates a sigilless/`:=` alias.
            //
            // `env_mut()` copies the env when it is shared, and the key is
            // almost never there: probe first (the latch keeps a never-written
            // key at one flag-word read), so a declaration in a loop body does
            // not copy the env once per iteration in a program that happens to
            // have bound a sigilless name somewhere (#15981).
            if crate::env::sigilless_readonly_keys_possible()
                && let Some(sym) = code.readonly_sym(idx)
                && self.env().contains_key_sym(sym)
            {
                self.note_shadowed_term_mark(code, sym, idx as u32);
                self.env_mut().remove_sym(sym);
            }
            // A fresh `my $x = ...` (or `my $x := ...`) declaration drops the
            // FORWARD sigilless `:=` alias (`alias::x = Y`) a PRIOR same-name
            // binding left, so `$x = v` no longer propagates to `Y`. Without
            // this, `my $a = h; $a := h` inside a loop leaks the NEXT iteration's
            // `my $a = ...` back into the loop variable `h` (the loop var is a
            // sigilless alias target). Only the FORWARD alias is dropped: reverse
            // aliases (`alias::Z = x`, another lexical bound TO `$x`) and
            // `local_bind_pairs` are preserved because a same-scope
            // redeclaration (`my $x = 2; my $y := $x; my $x = 3`) is the SAME
            // variable in raku, so `$y` must still track `$x`. A `:=`
            // declaration is no exception: one whose source is a variable
            // re-records its own forward alias further down (the `bind_source`
            // arm), and one bound to a VALUE (`my $r := substr-rw(...)`, a
            // Proxy, a call result) has no alias at all -- keeping a stale
            // `alias::r = x` from a caller's `my $r := $x` made the walk after
            // the store write this routine's Proxy into the caller's `$x`
            // (#9244).
            if crate::env::closure_meta_keys_possible()
                && let Some(sym) = code.alias_sym(idx)
                && self.env().contains_key_sym(sym)
            {
                self.env_mut().remove_sym(sym);
            }
            // Clear any readonly flag inherited from an earlier binding of this
            // bare name — a caller/outer-scope readonly param
            // (`sub f(Str $x){...}` vs. a callee's own `my $x`), or a previous
            // `my $x := <literal>` whose scope has already been left.
            // `readonly_vars` is keyed by bare name and is NOT cleared on
            // function entry or block exit, so without this a *fresh*
            // declaration inherits a marking that no longer describes it.
            //
            // This runs for `:=` declarations too. A declaration is the point
            // at which the name's readonly state is (re)established from
            // scratch: the bind's own marking is applied right AFTER this block
            // (`bind_marks_immutable` below) and by the trait/`MarkVarReadonly`
            // ops the parser now emits after the declaration, so clearing here
            // can no longer erase THIS declaration's own marking — only a stale
            // one. Strip the sigil to match the bare key form used by
            // `check_readonly_for_modify`.
            // Nothing is readonly yet: skip the sigil-strip + `Symbol::intern` of
            // the bare name (this runs on every declaration).
            if !self.lexicals.no_readonly_vars() {
                let sym = code.locals_sym.get(idx).copied();
                // A scalar local is stored under its bare name, which is the
                // key of its mark; `&name`, `@name` and `%name` keep their
                // sigil. The bare key belongs to a same-named `$name`, whose
                // mark (a parameter `$c`) a `my &c` or `my @c` must leave
                // alone (#18414, #23442).
                match sym {
                    Some(sym) => self.lexicals.unmark_readonly_sym(sym),
                    None => self.lexicals.unmark_readonly(name.trim_start_matches('$')),
                }
            }
            // A self-recursive closure declaration (`my $f = -> $n { $f($n-1) }`)
            // boxed this very local into a cell while evaluating its own
            // initializer, and the closure captured that cell. Both clears below
            // would orphan it — leaving `$f` as `Any` inside the closure — so keep
            // the cell and let the store below write THROUGH it. See
            // `CompiledCode::self_capture_decl_locals`.
            let self_captured_decl = !code.self_capture_decl_locals.is_empty()
                && code
                    .locals_sym
                    .get(idx)
                    .is_some_and(|sym| code.self_capture_decl_locals.contains(sym));
            // Replace stale ContainerRef (or bound Proxy) in env with Nil so a
            // new `my $var` doesn't inherit a binding from an earlier scope: a
            // later `$var = v` lazy-syncs a Proxy from env and runs ITS STORE,
            // so a caller's `my $r := substr-rw($t, ...)` would receive this
            // routine's own `$r = v` (#9244). Keep the key
            // so saved frame propagation can still find it. Probed through the
            // pre-interned local Symbol (a by-name `get` would re-intern on every
            // declaration).
            if !self_captured_decl
                && let Some(sym) = code.locals_sym.get(idx).copied()
                && matches!(
                    self.env().get_sym(sym).map(Value::view),
                    Some(ValueView::ContainerRef(_) | ValueView::Proxy { .. })
                )
            {
                // A package `our` scalar's cell is published under the BARE env
                // key too (`OpCode::DeclareOurScalar`), so a consumer that
                // loads the module and then declares its own same-named `my`
                // lands here. That cell is not an enclosing frame's lexical —
                // it belongs to the package, and is reachable through its
                // qualified key and the `our` store regardless — so the key is
                // REMOVED rather than left holding `Nil`. Leaving a `Nil`
                // behind poisons the name: it is a live positive env hit that
                // the env<->locals reconciliation can pull back over this
                // fresh binding, so `my $s = 'mine'` read as `Nil` after the
                // next call into the module. Every other cell keeps the
                // existing `Nil` overwrite, which preserves the key for saved
                // frame propagation.
                if self
                    .lexicals
                    .our_scalar_cell_names
                    .contains(&code.locals[idx])
                {
                    self.env_mut().remove_sym(sym);
                } else {
                    self.env_mut().insert_sym(sym, Value::NIL);
                }
            }
            // Per-iteration freshness for box-on-capture (lever C Slice 2): if a
            // previous iteration's closure boxed this loop-body `my` into a
            // ContainerRef (now sitting in the slot), the redeclaration is a
            // *fresh binding* — clear the stale cell so the assignment below
            // writes a new plain value instead of writing *through* the old Arc
            // (which would corrupt the prior iteration's captured closure).
            // ... unless another lexical OF THIS FRAME was `:=`-bound to this
            // slot (`my $x = 2; my $y := $x; my $x = 3`). Raku treats a
            // same-scope redeclaration as the SAME variable — it only warns
            // "Redeclaration of symbol" — so `$y` must read 3, and clearing the
            // cell here would strand it on the old value. `local_bind_pairs` is
            // per-call-frame (saved and restored around every call) and records
            // exactly the `:=` source→target slot pairs of this frame, so it
            // does not match the capture-boxed loop local this clear exists for
            // (whose cell is shared with a CLOSURE, not with a sibling slot).
            //
            // A dynamic declaration (`my $*X`) is the exception: a `:=` that read
            // the CALLER's `$*X` (`my $h := $*X` before the block that declares
            // `my $*X`) is not a sibling lexical of the new variable, and its pair
            // would make the fresh `$*X`'s writes land in `$h` (#14875).
            if code.locals[idx]
                .trim_start_matches(['$', '@', '%', '&'])
                .starts_with('*')
            {
                self.local_bind_pairs.retain(|&(source, _)| source != idx);
            }
            let bound_by_sibling_lexical = self
                .local_bind_pairs
                .iter()
                .any(|&(source, _)| source == idx);
            if !self_captured_decl
                && !bound_by_sibling_lexical
                && matches!(self.locals[idx].view(), ValueView::ContainerRef(_))
            {
                // An object hash's key type lives on its hash (#21148): the
                // cleared slot keeps an empty hash that still carries it, for
                // the store's coercion and tagging below to read.
                self.locals[idx] = match &old_hash_key_type {
                    Some(key_type) => Value::hash(crate::value::HashData {
                        key_type: Some(key_type.clone()),
                        ..Default::default()
                    }),
                    None => Value::NIL,
                };
            }
        }

        // Apply the `:=`-to-immutable-literal marking decided above, now that
        // the declaration bookkeeping has cleared any stale marking for this
        // bare name. A `$` name bound straight to a literal has no container of
        // its own, so rakudo's assignment error is X::AdHoc "Cannot assign to
        // an immutable value".
        //
        // Only a DECLARATION re-decides the cell its slot holds: that cell is
        // the variable's own. A rebind (`$z := 5`) replaces the binding, and
        // the cell the slot still holds may be shared with another variable
        // (`my $z := $y`, whose cell the bind decided writable, #11539) --
        // re-deciding it would make `$y` readonly too. The rebind's new
        // binding cell carries the kind itself (see `readonly_binding_kind`).
        // Its own slot alone: another slot of the name, or the env, may hold
        // an outer scope's variable.
        let readonly_mark = if bind_marks_immutable || bind_marks_non_scalar_container {
            Some(crate::ast::ReadonlyKind::Immutable)
        } else if bind_marks_type_object {
            Some(crate::ast::ReadonlyKind::TypeObject)
        } else if bind_marks_itemized_scalar {
            // A readonly Scalar holds the itemized aggregate: the name owns a
            // container (so `.VAR` is `Scalar`), but cannot be assigned through.
            Some(crate::ast::ReadonlyKind::Alias)
        } else if (is_vardecl || is_rebind)
            && scalar_bind
            && let ValueView::ContainerRef(cell) = raw_popped.view()
        {
            // `my $q := f($r)` for a `sub f($x) { $x }`: the read-only container
            // of the parameter, which no element store fills either.
            cell.readonly_kind()
        } else {
            None
        };
        // A sigilless term is the value itself: an Array or a Hash takes the
        // store, any other value refuses it by its name.
        let readonly_mark = if sigilless {
            readonly_mark
                .filter(|_| !Self::sigilless_store_goes_into(&raw_popped.deref_container()))
                .map(|_| crate::ast::ReadonlyKind::ImmutableValue)
        } else {
            readonly_mark
        };
        // A code variable is marked under its exact `&name` key below, never
        // under the bare name: that is the key of a same-named `$name`, which
        // a `my &name := ...` must not make readonly (#18414).
        if let Some(kind) = readonly_mark.filter(|_| !code.locals[idx].starts_with('&')) {
            // A `$` local is stored under its bare name, whose symbol the
            // chunk already holds: no `String` and no intern per bind.
            let local = code.locals[idx].as_str();
            let bare = local.trim_start_matches(['$', '@', '%', '&']);
            let bare_sym = match code.locals_sym.get(idx) {
                Some(&sym) => sigilless_or_code_sym(sym),
                None => Symbol::intern(bare),
            };
            self.lexicals.mark_readonly_sym_with(bare_sym, kind);
            if is_vardecl {
                self.record_readonly_on_slot(idx, kind);
            }
        }
        // Code variables retain their sigil in the lexical store. Keep an
        // exact key too, so an unrelated `$f` cannot decide whether `&f` has
        // a writable source container during an indexed bind.
        if code.locals[idx].starts_with('&') {
            let kind = if code_var_bind {
                Some(crate::ast::ReadonlyKind::ImmutableValue)
            } else if bind_marks_immutable || bind_marks_non_scalar_container {
                Some(crate::ast::ReadonlyKind::Immutable)
            } else if bind_marks_type_object {
                Some(crate::ast::ReadonlyKind::TypeObject)
            } else if bind_marks_itemized_scalar {
                Some(crate::ast::ReadonlyKind::Alias)
            } else {
                None
            };
            if let Some(kind) = kind {
                self.lexicals.mark_readonly_with(&code.locals[idx], kind);
                self.record_readonly_on_own_binding(code, &code.locals[idx], kind);
            }
        }

        // Lazily convert pending alias bind names into local_bind_pairs.
        self.resolve_pending_alias_binds(code);

        let name = &code.locals[idx];
        // The slot's symbol, so the typed-lexical probes below hash no string.
        let name_sym = code.locals_sym.get(idx).copied();
        // An `@` name bound to a List (`@q := (1, 2)`, the slice
        // `@s := @array[1, 2]`), a Range or a Blob holds no Array to replace:
        // the assignment stores into the bound value's elements or is refused
        // (`vm_bound_list_store`). `vm_var_assign_local.rs` does the same for
        // an assignment in expression context.
        //
        // A `my @x` declaration is never such a write: it creates a fresh
        // container even when the slot still holds an earlier same-named
        // variable's bound slice (a `for` body's `@x := @y.sort.List`, whose
        // List carries `@y`'s element cells, shares the slot with a later
        // `my @x` in another block), as the `SetGlobal` twin already decides.
        //
        // Nor is the initializer of a declaration that made its container
        // first (`my @a is blob8 = 1, 2`): the Blob below is built from it.
        let fills_declared_container = has_explicit_initializer && !is_vardecl;
        if !is_bind
            && !is_rebind
            && !is_vardecl
            && name.starts_with('@')
            && !(fills_declared_container
                && self.locals[idx].with_deref(|v| matches!(v.view(), ValueView::Instance { .. })))
            && crate::vm::vm_bound_list_store::is_bound_positional_store_target(&self.locals[idx])
        {
            let holder = self.locals[idx].clone();
            self.store_into_bound_positional(&holder, &raw_popped)?;
            return Ok(());
        }
        // Capture the old hash Arc before assignment for circular reference fixup.
        let old_hash_arc = if name.starts_with('%') {
            if let ValueView::Hash(arc) = self.locals[idx].view() {
                Some(crate::gc::Gc::as_ptr(&arc) as usize)
            } else {
                None
            }
        } else {
            None
        };
        // Capture the old array Arc before assignment for circular reference fixup.
        let old_array_arc = if name.starts_with('@') {
            if let ValueView::Array(arc, _) = self.locals[idx].view() {
                Some(crate::gc::Gc::as_ptr(&arc) as usize)
            } else {
                None
            }
        } else {
            None
        };
        // Container identity (roast/S32-array/splice.t): a plain whole-array/hash
        // *assignment* (`@a = ...`, not `my @a = ...` and not `:=`) mutates the
        // EXISTING container in place, so any other holder of the same backing
        // `Gc` (e.g. `@a` captured by value into a list `(0, @a)` / a `\param`
        // capture) observes the update — matching Raku's stable container
        // identity. We snapshot the live backing `Gc` here and, after all the
        // value-shaping/metadata logic has produced the final container, copy
        // its contents back into this original `Gc` rather than swapping the
        // slot to a fresh pointer. Only for real reassignment: a `my` decl
        // creates a fresh container each time (a captured reference from a
        // prior iteration must NOT see the new declaration's value).
        // Anonymous containers (`my %`, `my @`) all compile to the single reused
        // slot name `%__ANON_HASH__` / `@__ANON_ARRAY__`, so each successive
        // declaration is a DISTINCT logical variable that merely shares a slot.
        // In-place reassignment there would alias two unrelated anonymous
        // containers (e.g. `(my % = ...), (my % = ...)` in a list), so exclude
        // anon names and let them take the fresh-container (replace) path.
        //
        // The one exception is the initializer of a declaration that already
        // made its container (`my % is default(42) = o => 768`): an explicit
        // initializer without the declaration mark is stored INTO it.
        let is_anon_container =
            crate::runtime::utils::has_anon_marker(name) && !fills_declared_container;
        // A private aggregate attribute (`@!x = ...` / `%!x = ...`) assigns
        // into the container the INSTANCE holds: the attribute cell is the
        // store of record, and the frame's slot is only a possibly stale
        // reference to it (ADR-18356 D2). Without this, the store replaced the
        // attribute's container, so a holder of it (`my $y = @!x`, an
        // accessor's result, a `:=` alias) kept the old contents -- rakudo's
        // `Array.STORE` keeps the container (#19399).
        //
        // After a twiddled `clone` the attribute shares its container with
        // the other object, and this store gives it one of its own instead
        // (`src/vm/vm_attr_detach.rs`, #19617): no in-place refill at all.
        let attr_store_detaches = code.is_private_aggregate_attr_slot(idx)
            && !is_bind
            && !is_rebind
            && !is_vardecl
            && self.self_attr_slot_store_detaches(code, idx);
        let attr_cell_container = if code.is_private_aggregate_attr_slot(idx)
            && !is_bind
            && !is_rebind
            && !is_vardecl
            && !attr_store_detaches
        {
            self.read_self_attr_cell_slot(code, idx)
        } else {
            None
        };
        let inplace_source = attr_cell_container.as_ref().unwrap_or(&self.locals[idx]);
        let inplace_old_array: Option<crate::gc::Gc<crate::value::ArrayData>> = if name
            .starts_with('@')
            && !is_bind
            && !is_rebind
            && !is_vardecl
            && !is_anon_container
            && !attr_store_detaches
        {
            if let ValueView::Array(gc, _) = inplace_source.view() {
                Some(gc.clone())
            } else {
                None
            }
        } else {
            None
        };
        let inplace_old_hash: Option<crate::gc::Gc<crate::value::HashData>> = if name
            .starts_with('%')
            && !is_bind
            && !is_rebind
            && !is_vardecl
            && !is_anon_container
            && !attr_store_detaches
        {
            if let ValueView::Hash(gc) = inplace_source.view() {
                Some(gc.clone())
            } else {
                None
            }
        } else {
            None
        };
        let mut val = if name.starts_with('%') {
            // An immutable associative (Map, Set, Bag, Mix) is not reassigned.
            if !is_vardecl
                && !is_bind
                && let Some(err) = crate::vm::vm_check_read_only::immutable_associative_assignment(
                    name,
                    &self.locals[idx],
                )
            {
                return Err(err);
            }
            if is_bind {
                // A `%`-sigil bind takes the Associative itself, not an
                // itemized holder of one — and that has to happen BEFORE the
                // implicit-Associative check, which sees a `$`-wrapped hash as
                // a non-Associative and rejects it outright.
                let raw_popped = raw_popped.deitemize_for_sigil_bind();
                let decl = self.bind_store_decl(code, idx, is_vardecl);
                self.check_associative_bind_value(decl, name, &raw_popped, marks.trait_init())?;
                // `:=` binding preserves containers — skip coercion. But the
                // bound container must conform to a typed-hash variable's
                // declared value type: `my Int %h := <untyped hash>` dies
                // because the RHS is `Hash[Any,Any]`, not `Associative[Int]`.
                self.check_hash_bind_value_type(decl, name, &raw_popped)?;
                raw_popped
            } else if is_constant {
                // `constant %x` preserves Associative containers (Hash, Bag, Set, Mix, Pair).
                // Non-Associative values (Lists) are coerced to Map.
                // Non-Associative Instance objects get .Map called for coercion.
                self.coerce_constant_hash_value(name, raw_popped)?
            } else {
                let decl = self.local_store_decl(code, idx);
                self.coerce_hash_store_value(decl, name, raw_popped, None, is_vardecl)?
            }
        } else if is_bind
            && !is_vardecl
            && let Some(expected) = self.array_quanthash_constraint(name, &self.locals[idx])
        {
            self.bind_declared_container_value(&expected, &raw_popped)?
        } else if name.starts_with('@') {
            if is_bind {
                // `:=` binding preserves the RHS container directly, but a
                // typed array target still requires a declared Positional[T].
                // Do not accept an untyped Array merely because its current
                // elements happen to match the target element type.
                self.check_array_bind_value_type(
                    self.bind_store_decl(code, idx, is_vardecl),
                    name,
                    &raw_popped,
                )?;
            }
            if (has_explicit_initializer || !is_vardecl)
                && !is_constant
                && !is_bind
                && raw_popped.is_nil()
                && let Some(constraint) = self.slot_type_constraint(code, idx, name, name_sym)
            {
                // A bare Nil assigned to a typed `@` array reverts to the element
                // type's default. A definite (`:D`) element type has no default
                // type object, so it dies (`my Int:D @a = Nil`); a non-definite
                // element type produces the element type object
                // (`my Bool @a = Nil` -> `Array[Bool].new(Bool)`). Rewrite the
                // bare Nil into a single-element `[Nil]` so the element coercion
                // below turns it into that type object.
                if self.constraint_refuses_nil(&constraint) {
                    let err = runtime::utils::type_check_assignment_typed_error(
                        name,
                        &constraint,
                        &Value::NIL,
                    );
                    return Err(self.with_complaint(err));
                }
                raw_popped = Value::real_array(vec![Value::NIL]);
            }
            // Native typed arrays cannot store lazy sequences — check before
            // eager evaluation so the error is raised even if the sequence is
            // infinite.
            if let Some(constraint) = self.slot_type_constraint(code, idx, name, name_sym)
                && crate::runtime::native_types::is_native_array_element_type(&constraint)
            {
                let is_lazy_value = match raw_popped.view() {
                    ValueView::Array(_, kind) => kind.is_lazy(),
                    ValueView::LazyList(_) => true,
                    ValueView::Seq(body) => body.is_io_lines_source(),
                    _ => false,
                };
                if is_lazy_value {
                    let declared = format!("array[{}]", constraint);
                    return Err(RuntimeError::typed(
                        "X::Cannot::Lazy",
                        [
                            (
                                "message".to_string(),
                                Value::str(format!("Cannot store a lazy list onto a {}", declared)),
                            ),
                            ("action".to_string(), Value::str_from("store")),
                        ]
                        .into_iter()
                        .collect(),
                    ));
                }
                // An infinite Range (`-Inf..0e0`, `0e0..Inf`) cannot initialize a
                // native typed array. Detect it on the raw value *before*
                // materialization — `value_to_list` would otherwise expand a
                // left-infinite range to a capped finite list, hiding the
                // laziness. Mirrors `coerce_typed_array_elements`' per-item
                // check (action `initialize`, `array[$t]`).
                if raw_popped.is_range()
                    && crate::builtins::methods_0arg::is_value_lazy(&raw_popped)
                {
                    return Err(RuntimeError::typed(
                        "X::Cannot::Lazy",
                        [
                            (
                                "message".to_string(),
                                Value::str(format!(
                                    "Cannot initialize an array of {} with a lazy list",
                                    constraint
                                )),
                            ),
                            ("action".to_string(), Value::str_from("initialize")),
                            (
                                "what".to_string(),
                                Value::str(format!("array[{constraint}]")),
                            ),
                        ]
                        .into_iter()
                        .collect(),
                    ));
                }
            }
            // Read before the generic arm below moves `raw_popped` out.
            let raw_was_nil = raw_popped.is_nil();
            let mut assigned = if is_constant {
                // `constant @x` stores a List, not an Array.
                // Explicit Arrays ([1,2,3]) are preserved.
                // Instance objects that do Positional are kept as-is.
                // Non-Positional objects have .cache called for coercion.
                match raw_popped.view() {
                    ValueView::Array(items, kind) if kind.is_real_array() => {
                        Value::array_with_kind(items.clone(), kind)
                    }
                    ValueView::Array(items, _) => {
                        Value::array_with_kind(items.clone(), crate::value::ArrayKind::List)
                    }
                    // The List of a gather, which runs as it is read.
                    ValueView::Seq(body) if body.is_gather_source() => raw_popped.clone(),
                    ValueView::Seq(body) if body.is_io_lines_source() => {
                        let body = std::sync::Arc::clone(&body);
                        let items = self.reify_seq_body(&body)?;
                        Value::array_with_kind(
                            crate::gc::Gc::new(crate::value::ArrayData::new(items)),
                            crate::value::ArrayKind::List,
                        )
                    }
                    ValueView::Seq(items)
                    | ValueView::HyperSeq(items)
                    | ValueView::RaceSeq(items) => {
                        let body = std::sync::Arc::clone(&items);
                        match self.lazy_array_of_unread_iterator(&body)? {
                            Some(lazy) => lazy,
                            None => Value::array_with_kind(
                                crate::gc::Gc::new(crate::value::ArrayData::new(body.to_vec())),
                                crate::value::ArrayKind::List,
                            ),
                        }
                    }
                    // CoerceToList leaves a Range intact because a constant
                    // @ bound to one is a lazy Positional range, not a List
                    // containing the Range as its only element.
                    ValueView::Range(..)
                    | ValueView::RangeExcl(..)
                    | ValueView::RangeExclStart(..)
                    | ValueView::RangeExclBoth(..)
                    | ValueView::GenericRange { .. } => raw_popped.clone(),
                    // `CoerceToList` runs first for every `constant @x` and has
                    // already applied the constant-@ list semantics, including the
                    // decision to keep an unreifiable lazy list lazy (Digest::SHA2's
                    // `constant @primes = grep *.is-prime, 2 .. *` is infinite).
                    // Re-wrapping it here made `@primes[^8]` read `([...] Nil Nil …)`.
                    ValueView::LazyList(_) => raw_popped.clone(),
                    ValueView::Instance { class_name, .. } => {
                        // Check if Instance does Positional — if so, keep as-is.
                        let cn = class_name.resolve();
                        let does_positional = matches!(
                            cn.as_str(),
                            "Array"
                                | "List"
                                | "Slip"
                                | "Seq"
                                | "Range"
                                | "Buf"
                                | "Blob"
                                | "utf8"
                                | "buf8"
                                | "buf16"
                                | "buf32"
                        ) || self
                            .types
                            .class_composed_roles(&cn)
                            .is_some_and(|roles| roles.iter().any(|r| r == "Positional"));
                        if does_positional {
                            raw_popped.clone()
                        } else {
                            // Call .cache on non-Positional to coerce.
                            let cached_val = self.try_compiled_method_or_interpret(
                                raw_popped.clone(),
                                "cache",
                                vec![],
                            )?;
                            // Check that .cache returned a Positional
                            let is_pos = matches!(
                                cached_val.view(),
                                ValueView::Array(..)
                                    | ValueView::Seq(_)
                                    | ValueView::HyperSeq(_)
                                    | ValueView::RaceSeq(_)
                                    | ValueView::Slip(_)
                                    | ValueView::LazyList(_)
                            );
                            if !is_pos {
                                let got_type = crate::runtime::utils::value_type_name(&cached_val);
                                let mut attrs = std::collections::HashMap::new();
                                attrs.insert("got".to_string(), cached_val);
                                attrs.insert(
                                    "expected".to_string(),
                                    Value::package(crate::sym!("Positional")),
                                );
                                attrs.insert(
                                    "message".to_string(),
                                    Value::str(format!(
                                        "Type check failed in assignment to {}; expected Positional but got {}",
                                        name, got_type
                                    )),
                                );
                                let ex = Value::make_instance(crate::sym!("X::TypeCheck"), attrs);
                                let mut err = RuntimeError::new(format!(
                                    "Type check failed in assignment to {}; expected Positional but got {}",
                                    name, got_type
                                ));
                                err.exception = Some(Box::new(ex));
                                return Err(err);
                            }
                            // Coerce cached result to List
                            match cached_val.view() {
                                ValueView::Array(items, _) => Value::array_with_kind(
                                    items.clone(),
                                    crate::value::ArrayKind::List,
                                ),
                                ValueView::Seq(items)
                                | ValueView::HyperSeq(items)
                                | ValueView::RaceSeq(items) => Value::array_with_kind(
                                    crate::gc::Gc::new(crate::value::ArrayData::new(
                                        items.to_vec(),
                                    )),
                                    crate::value::ArrayKind::List,
                                ),
                                _ => Value::array_with_kind(
                                    crate::gc::Gc::new(crate::value::ArrayData::new(vec![
                                        cached_val.clone(),
                                    ])),
                                    crate::value::ArrayKind::List,
                                ),
                            }
                        }
                    }
                    _ => Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(vec![raw_popped.clone()])),
                        crate::value::ArrayKind::List,
                    ),
                }
            } else if is_bind {
                self.bind_positional_value(name, &raw_popped)?
            } else if let Some(elements) = {
                let decl = self.local_store_decl(code, idx);
                let current = self.locals[idx].clone();
                self.native_array_buffer_elements(decl, name, &current, &raw_popped)
            } {
                elements
            } else if let Some(decomposed) = self.decomposed_instance_for(name, &raw_popped)? {
                // A `does Iterable` instance populates the array through its own
                // `iterator` (raku: `my @a = $iterable` reifies `.iterator` into
                // the array), and an `is Array`/`is List` subclass distributes
                // its backing storage -- rakudo's `my @b = @vec` is
                // `[3, 2, 1, 4]`, not a one-element array holding the instance.
                decomposed
            } else {
                match raw_popped.view() {
                    ValueView::LazyList(list) => {
                        // An unreifiable lazy list (infinite spec / infinite
                        // pipe / `lazy`-marked) survives `@`-assign as the
                        // lazy tail of the Array (ADR-19760). A plain finite
                        // gather (or a pipe over one) is `.is-lazy` False and
                        // materializes eagerly, but for the staging temp of a
                        // destructuring: each target pulls what it takes.
                        let staging =
                            crate::vm::vm_var_assign_nil_decay::is_destructure_staging_temp(name);
                        if list.preserve_lazy_on_array_assign()
                            || (staging && list.draws_on_open_source())
                        {
                            if staging {
                                // The destructuring staging temp is the RHS list
                                // itself, not a user Array.
                                raw_popped.clone()
                            } else {
                                // The array itself, its elements still to come
                                // from the list (ADR-19760).
                                crate::vm::vm_array_lazy_tail::named_lazy_tailed_array(
                                    raw_popped.clone(),
                                    name,
                                )
                            }
                        } else {
                            let forced = self.force_lazy_list_vm(&list)?;
                            Value::real_array(self.decay_nil_vec_elements(forced))
                        }
                    }
                    // An `IO::Handle.lines`/`.words` Seq (ADR-0034's
                    // `SeqSource::IoLines`, formerly the separate
                    // `LazyIoLines` value) was already reified in place by
                    // the `@`/`%`-target reify above (this whole match is
                    // reached only via that same `!is_bind && !is_rebind`
                    // path), so it needs no special case here — it falls to
                    // the generic `_` arm below like any other Seq.
                    // An infinite integer range (`1..*`) stays a reify LazyList
                    // instead of being capped to a 100k `ArrayKind::Lazy` Array. (L2)
                    // It is the array itself, its elements still to come from
                    // the range (ADR-19760).
                    // The destructuring staging temp (`my ($a, @r) = 1..*`) is
                    // the RHS list, not a user Array: it keeps the lazy list the
                    // destructure pulls from.
                    _ if crate::vm::vm_var_assign_nil_decay::is_destructure_staging_temp(name)
                        && runtime::utils::infinite_range_to_staging_list(&raw_popped)
                            .is_some() =>
                    {
                        runtime::utils::infinite_range_to_staging_list(&raw_popped).unwrap()
                    }
                    _ if let Some(source) = runtime::unbounded_range::lazy_list(&raw_popped) => {
                        crate::vm::vm_array_lazy_tail::named_lazy_tailed_array(
                            Value::lazy_list(crate::gc::Gc::new(source)),
                            name,
                        )
                    }
                    // `my @a = |(1..*)`: `|` rides an unreifiable lazy list in a
                    // one-item Slip (see `exec_make_slip_op`), which the array
                    // keeps lazy exactly as it does the bare list.
                    ValueView::Slip(items)
                        if crate::vm::vm_array_lazy_tail::is_lazy_array_slip(&items) =>
                    {
                        match items[0].view() {
                            ValueView::LazyList(list) => self.lazy_array_value(&list, name),
                            _ => runtime::coerce_to_array(raw_popped.clone()),
                        }
                    }
                    // `my @a = $x` with a `$`-held Slip: the single item is the
                    // Slip itself, one element, as rakudo's one-argument
                    // assignment keeps any itemized value whole (#20025). A
                    // bare Slip (`my @a = slip(1, 2)`) still flattens.
                    ValueView::Slip(_)
                        if raw_popped.slip_is_itemized()
                            && !crate::vm::vm_var_assign_nil_decay::is_destructure_staging_temp(
                                name,
                            ) =>
                    {
                        Value::real_array(vec![raw_popped.clone().with_slip_itemized(false)])
                    }
                    _ => {
                        // Resolve bound-element sentinels before coercing to
                        // array.  Assignment (not binding) creates new
                        // containers, so bound refs must be snapshotted.
                        // The popped RHS is moved, not cloned: a temporary list
                        // (`my @a = $str.split(...)`) is then this target's only
                        // holder, so `into_list_assignment_container` below keeps it
                        // instead of copying it element by element. A source
                        // another holder still has (`my @b = @a`) is copied
                        // there as before. Its Nil-ness was read above.
                        let other = self.resolve_assigned_elements(std::mem::replace(
                            &mut raw_popped,
                            Value::NIL,
                        ));
                        // A native element refuses a type object item before
                        // `coerce_to_array` turns it into the zero (#21395).
                        let decl = self.local_store_decl(code, idx);
                        let current = self.locals[idx].clone();
                        self.refuse_native_type_object_list_assign(decl, name, &current, &other)?;
                        if crate::vm::vm_var_assign_nil_decay::is_destructure_staging_temp(name) {
                            runtime::utils::coerce_to_staging_array(other)
                        } else {
                            crate::vm::vm_var_assign_ops::array_for_target(&current, other)?
                        }
                    }
                }
            };
            // An `@` (list-)assignment resets Nil elements to the target
            // container's own default (ADR-0049 slice 3: `Interpreter::
            // assign_store_nil_default`, which is typed_container_default-
            // based and consults the declared element type/`is default(...)`
            // when the container itself is not yet metadata-tagged) --
            // `my @a = (1,2)[1,2]` is `[2, Any]`, `my Int @a = 1, Nil, 3` is
            // `Array[Int].new(1, Int, 3)`. Binds keep the source values
            // untouched.
            if !is_bind {
                assigned = self.decay_nil_elements_for_var_assign(name, assigned)?;
                // ADR-0040 slice 2: a real `Array`'s elements are `Scalar`
                // containers. `coerce_to_array` already itemizes on its own
                // tail, but the arms above bypass it (the reified-LazyList
                // gather, the iterable-instance reify, the infinite-range
                // LazyList); hooking here covers the whole `@`-assign entry
                // with one call. A `:=` bind is deliberately excluded -- a
                // bound `List`'s elements are NOT containers (§1.6/row 24).
                assigned = crate::vm::vm_var_assign_nil_decay::itemize_elements_for_var_assign(
                    name, assigned,
                );
                // The Proxy half of the same boundary: those elements are
                // `Scalar` containers, so `my @a = (1, $p, 3)` FETCHes each one
                // on the way in (`fetch_proxy_container_elements`).
                assigned = self.fetch_proxy_container_elements(assigned)?;
            }
            // `@a = Nil` resets to the *outgoing container's* own
            // `is default(...)` -- see `array_assign_nil_container_default`.
            if !is_bind && raw_was_nil {
                let old = self.locals[idx].clone();
                if let Some(reset) = self.array_assign_nil_container_default(name, &old) {
                    assigned = reset;
                }
            }
            // Mark a genuine bound array SLICE (`@slice := @array[1,2]`,
            // `@s := %h<a b>`, roast/S09-subscript/slice.t): its OWN elements are
            // shared `ContainerRef` cells or entry tokens. The mark lives on
            // the bound value (`ArrayData::bound_slice`, ADR-0097) and is
            // the ONLY trigger for the write-through behavior in
            // `vm_var_assign_local.rs`/this file's non-bind path — "elements
            // are cells" alone is NOT a safe signal, since unrelated machinery
            // (e.g. `.grep`'s rw-topic element promotion) can also leave cell
            // elements in a plain array that must keep plain replace semantics.
            // A slice is a `List` of its source's cells (raku: `(my @s :=
            // %h<a b>).WHAT` is `List`). A real `Array` is never one: it is a
            // container the program already holds (`my @n := cond ?? @!a !!
            // @!b`), whose own element cells a `for` topic or an element bind
            // left there, and flagging it would copy it and detach the
            // binding (#20674).
            if is_bind
                && name.starts_with('@')
                && let ValueView::Array(items, kind) = assigned.view()
                && kind.is_immutable_list()
                && !items.bound_slice
                && items
                    .iter()
                    .any(|v| v.is_container_ref() || v.is_hash_entry_ref_value())
            {
                assigned = assigned.with_bound_slice_flag();
            }
            // A shaped source is copied: into the target's shape, or as the
            // list of its elements into a plain array. A shaped declaration
            // (`my @a[5]`) has no source, its value is the `[5]` spec.
            if !is_bind
                && !is_shaped_decl
                && (has_explicit_initializer || !is_vardecl)
                && !crate::vm::vm_var_assign_nil_decay::is_destructure_staging_temp(name)
            {
                // `@!x` lives in the invocant's attribute cell.
                let current = (!is_vardecl).then(|| {
                    self.read_self_attr_cell_slot(code, idx)
                        .unwrap_or_else(|| self.locals[idx].clone())
                });
                if let Some(copied) = self.assign_from_shaped(current.as_ref(), &assigned)? {
                    assigned = copied;
                }
            }
            // Preserve shaped array property on re-assignment, but only if the
            // new value is NOT already a shaped array (e.g. from Array.new(:shape(...)))
            let assigned_has_own_shape = crate::runtime::utils::shaped_array_shape(&assigned)
                .is_some()
                || matches!(
                    assigned.view(),
                    ValueView::Array(
                        _,
                        crate::value::ArrayKind::Shaped | crate::value::ArrayKind::ItemShaped
                    )
                )
                || crate::value::shaped_array::jagged_array_shape(&assigned).is_some();
            // Read the LHS's current value THROUGH a shared `ContainerRef` cell:
            // a `$scalar = @arr` share (`MarkArrayShareSource`) or an rw/`\(...)`
            // argument capture (`WrapVarRef`) replaces this slot with the cell,
            // and a bare `shaped_array_shape` on the cell answers `None` — which
            // silently turned the next whole assignment into an unshaped,
            // truncated array (`my @a[4]; peek(@a); @a = "x","y"` gave 2 elems).
            let lhs_shape = self.locals[idx].with_deref(crate::runtime::utils::shaped_array_shape);
            // An array with a shape (a jagged `my @a[2;*]` too, #19282) keeps
            // it: the assigned list is taken as its declaration takes it.
            if !is_bind
                && !is_shaped_decl
                && !assigned_has_own_shape
                && let Some(refilled) = {
                    let current = self.locals[idx].clone();
                    self.refill_shaped_array(&current, &assigned)?
                }
            {
                assigned = refilled;
            } else if !is_bind
                && !is_shaped_decl
                && (has_explicit_initializer || !is_vardecl)
                && lhs_shape.is_none()
                && assigned_has_own_shape
                && let ValueView::Array(items, _) = assigned.view()
            {
                // The LHS is a plain (non-shaped) `@` array but the RHS is a
                // shaped array. Raku `=` copies element VALUES and drops
                // shaped-ness: `my @u = @shaped` yields a growable unshaped
                // Array (`.shape` is `(*)`), so a later `@u = ...` is not
                // truncated to the original fixed dimension. Binding (`:=`)
                // keeps the shaped value, so this is guarded on `!is_bind`.
                // A *shaped declaration* (`my @a[5]`) has no RHS initializer —
                // its shaped value comes from the `[5]` spec, not a source array —
                // so `has_explicit_initializer || !is_vardecl` keeps that shape.
                let items = if items.shape.is_some() {
                    let mut data = (**items).clone();
                    data.shape = None;
                    crate::gc::Gc::new(data)
                } else {
                    items.clone()
                };
                assigned = Value::array_with_kind(items, crate::value::ArrayKind::Array);
            }
            // A captured variable's slot holds the cell around the Blob.
            let class_name = self.locals[idx].with_deref(|held| match held.view() {
                ValueView::Instance { class_name, .. } => Some(class_name),
                ValueView::Package(class_name) => Some(class_name),
                _ => None,
            });
            // When the old local slot holds a Buf/Blob (e.g. from a
            // previous loop iteration or redeclaration), VarDecl (`my @a`)
            // must be allowed to overwrite it. Plain assignments (`@a = ...`)
            // also come through SetLocal; for those, Blob is immutable and
            // Buf coerces through Buf.new to preserve the container type.
            if let Some(class_name) = class_name
                && !is_vardecl
            {
                let class = class_name.resolve();
                let is_blob = crate::runtime::utils::is_blob_like_class(&class);
                if is_blob && !fills_declared_container && !class.starts_with("utf") {
                    return Err(RuntimeError::assignment_ro(None));
                }
                if is_blob || crate::runtime::utils::is_buf_like_class(&class) {
                    let items = runtime::value_to_list(&assigned)
                        .into_iter()
                        .map(|v| Value::int(runtime::to_int(&v)))
                        .collect::<Vec<_>>();
                    assigned = self.try_compiled_method_or_interpret(
                        Value::package(class_name),
                        "new",
                        items,
                    )?;
                }
            }
            assigned
        } else {
            let v = raw_popped;
            // Only a plain `=` assignment installs a Scalar container; binds
            // (`:=`), rebinds, and `constant` install the value itself.
            if is_bind
                || scalar_bind
                || param_raw_bind
                || is_rebind
                || is_constant
                || crate::vm::vm_run_loop::is_identity_scalar_restore(&self.locals[idx], &v)
            {
                v
            } else if name == "_" && crate::vm::vm_run_loop::topic_holds_scalar(&self.locals[idx]) {
                Self::itemize_scalar_store_value(v)
            } else {
                Self::itemize_scalar_store(name, v)
            }
        };
        // The Proxy half of ADR-0040's store boundary for a `%` container: a
        // Hash value is a `Scalar` container, so `my %h = (k => $p)` FETCHes on
        // the way in. (`@` is hooked inside its own branch, beside the
        // element itemization it mirrors.)
        if !is_bind && !is_rebind && name.starts_with('%') {
            val = self.fetch_proxy_container_elements(val)?;
        }
        // An assignment into a Proxy hands its STORE the value as written: a
        // `Nil` is the Proxy's to interpret (`STORE => -> $, \v { … if v ===
        // Nil }`), not a request to fall back to a default (Env's `$USER =
        // Nil` deletes the variable).
        let stores_into_proxy = !is_bind
            && !is_rebind
            && !scalar_bind
            && !is_vardecl
            && matches!(self.locals[idx].view(), ValueView::Proxy { storer, .. } if !storer.is_nil());
        // A scalar attribute bound to a `:D` container cannot reset to the
        // container's type object: the `Nil` is refused by the check below.
        let nil_into_definite_attr_cell = val.is_nil()
            && !is_bind
            && !is_rebind
            && !is_vardecl
            && name_is_attr_twigil(&code.locals[idx])
            && self
                .self_attr_bound_cell_constraint(&code.locals[idx])
                .is_some_and(|tc| self.constraint_refuses_nil(&tc));
        // A container with a custom descriptor (ADR-20492) maps the `Nil` to
        // `$desc.default` itself, in its store protocol
        // (`cell_store_descriptor_hook`), so none of the resets below apply.
        let stores_into_hooked_cell = val.is_nil()
            && !is_bind
            && !is_rebind
            && !is_vardecl
            && matches!(self.locals[idx].view(),
                ValueView::ContainerRef(cell) if crate::value::cell_descriptor_hook::is_hooked(&cell));
        if !val.is_nil()
            || stores_into_proxy
            || nil_into_definite_attr_cell
            || stores_into_hooked_cell
        {
        } else if !is_bind
            && !is_rebind
            && !scalar_bind
            && !is_vardecl
            && let Some(default) = self.missing_element_nil(&self.locals[idx].clone())?
        {
            val = default;
        } else if !is_bind
            && !is_rebind
            && !scalar_bind
            && name_is_attr_twigil(name)
            && let Some(reset) = {
                let name = name.clone();
                self.self_attr_container_reset(&name)
            }
        {
            val = reset;
        } else if !is_bind
            && !is_rebind
            && !is_vardecl
            && !cell_answers_nil_reset(&self.locals[idx])
            && let Some(decayed) = self.sigilless_alias_nil_decay(code, idx)
        {
            // A sigilless alias of another variable: the Nil decays against
            // that variable's container, not this name (#11110).
            val = decayed;
        } else if (!self.locals[idx].is_nil() || name_is_attr_twigil(name))
            // (The slot of an attribute is no storage: a block of a method
            // has nothing in it.)
            && let Some(def) = self.var_default(name)
        {
            val = def.clone();
        } else if !is_bind
            && !is_rebind
            && let Some(def) = crate::vm::vm_helpers::container_cell_default(&self.locals[idx])
        {
            // The slot is an alias of another container (an `is rw` parameter,
            // a `for` alias, a `:=` binding): the `Nil` decays to THAT
            // container's default, which the cell carries (#9831).
            val = def;
        } else if !is_bind
            && !is_rebind
            && !is_vardecl
            && !name.starts_with(['@', '%', '&'])
            && let Some(cell) = held_value_cell(&self.locals[idx])
            && (cell.default_value().is_some()
                || crate::value::lookup_container_constraint(&cell).is_some())
        {
            // Without an `is default`, the aliased container's `of` type
            // object is what the `Nil` resets to: `my $r := $obj.typed-attr;
            // $r = Nil` stores `Int`, not this untyped name's `Any` (#18755).
            val = self.cell_nil_reset_value(&cell);
        }
        // For array variables with `is default(X)`, replace Nil elements
        // with the default value (Raku container semantics).
        if name.starts_with('@')
            && let Some(def) = self.var_default(name).cloned()
            && let ValueView::Array(items, kind) = val.view()
        {
            // Only a `Nil` store falls back to the default: an explicit `Any`
            // is data (`my @a is default(7) = Nil, Any` is `[7, Any]`).
            let is_hole = |v: &Value| v.is_nil();
            let has_holes = items.iter().any(is_hole);
            if has_holes {
                let replaced: Vec<Value> = items
                    .iter()
                    .map(|v| if is_hole(v) { def.clone() } else { v.clone() })
                    .collect();
                val = Value::array_with_kind(
                    crate::gc::Gc::new(crate::value::ArrayData::new(replaced)),
                    kind,
                );
            }
        }
        // Skip typed container coercion for `:=` binding — it would create
        // a new Arc and lose container identity (e.g. Map metadata).
        //
        // Also skip it for a `constant` declaration: `@`/`%` constants are
        // always untyped (a typed one is rejected as X::ParametricConstant at
        // compile time), so `coerce_typed_container_assignment` can only ever
        // rebuild the hash into a plain `Value::hash(...)` — dropping the
        // `declared_type: "Map"` metadata that `coerce_constant_hash_value`
        // just embedded. A `constant %h = <a b>` must render as `Map.new(...)`,
        // and the coercion above already produced the final value.
        if !is_bind && !is_constant && (name.starts_with('@') || name.starts_with('%')) {
            let decl = self.local_store_decl(code, idx);
            val =
                self.coerce_typed_container_assignment(decl, name, val, has_explicit_initializer)?;
            // An attribute twigil's element type lives in the class registry,
            // which the name-keyed coercion above cannot see (`has Str @!c;
            // @!c = @x` as a statement lands here).
            let name = name.to_string();
            val = self.apply_attr_container_element_type(&name, val, false)?;
        }
        // Raku `@array = ...` / `%hash = ...` assigns INTO the existing container,
        // so its `is default(...)` element default survives the reassignment
        // (`my @a is default('N/A'); @a = Nil; @a[4]` still reads 'N/A'). The
        // freshly-built container carries no default of its own, and the Nil /
        // hole rebuilds above discard any grafted onto an intermediate value, so
        // regraft here — after all coercion/rebuilding — from the old container
        // (or the variable's registered default).
        if !is_bind
            && !is_vardecl
            && !is_constant
            && (name.starts_with('@') || name.starts_with('%'))
            && self.container_default(&val).is_none()
            && let Some(def) = self
                .container_default(&self.locals[idx])
                .or_else(|| self.var_default(name).cloned())
        {
            val = self.tag_container_default(val, def);
        }
        // A scalar attribute write from inside a method (`$!x = v` / `$.x = v`)
        // is compiled as an ordinary name assignment, so its declared type has
        // to be pulled from the class registry rather than the name-keyed
        // constraint lane. Resolving it HERE — the single pre-store
        // choke point — gives the attribute the same treatment as any other
        // typed scalar (type check, `:D`, coercion, native wrapping) before the
        // slot write and before the mirror into `self`'s cell. Skipped for a
        // Nil assignment, which resets the attribute to its own type object via
        // `reset_nil_untyped_scalar` in the `else` arm below.
        //
        // The declared constraint is read, compared and passed on as a `&str`
        // and never outlives this block, so it is BORROWED from the env's own
        // `Str` value rather than copied out of it: the copy was one malloc
        // and one free on every typed store (`my int $i = nqp::add_i($i, 1)`
        // paid both per iteration). The attribute fallback still owns its
        // string — it is built, not stored.
        let mut declared = self.slot_type_constraint_value(code, idx, name, name_sym);
        if declared.is_none()
            && (is_bind || is_rebind || scalar_bind)
            && !is_vardecl
            && code.declared_constraint(idx) != crate::binding_desc::DeclaredConstraint::Untyped
        {
            declared = self.rebound_declared_type(name).map(Value::str);
        }
        let declared_view = declared.as_ref().map(Value::view);
        let attr_constraint = match declared_view {
            Some(_) => None,
            None => (if is_bind || is_rebind || scalar_bind {
                self.scalar_attr_type_constraint(name)
            } else {
                self.scalar_attr_store_constraint(name, name_sym)
            })
            .or_else(|| {
                // The container a bound attribute holds is the store's
                // target; a rebind replaces it and is not checked.
                (!is_bind && !is_rebind && !scalar_bind)
                    .then(|| self.self_attr_bound_cell_constraint(name))
                    .flatten()
            })
            .filter(|tc| is_bind || scalar_bind || !val.is_nil() || self.constraint_checks_nil(tc)),
        };
        let constraint: Option<&str> = match &declared_view {
            Some(ValueView::Str(tc)) => Some(tc.as_str()),
            _ => attr_constraint.as_deref(),
        };
        // A `:=` bind — of a container (`is_bind`) or a plain scalar
        // (`scalar_bind`, e.g. `$x := foo()`) — never coerces: a coercion type
        // (`Array()`) converts what is assigned, and a bind takes a value of
        // its target or source type as it is (`sub f(Array() $x is copy)
        // { $x := SomeClass.new }`, Email::MIME's `Email::Simple.create`).
        let constraint = match constraint {
            Some(c)
                if (is_bind || scalar_bind) && crate::runtime::types::is_coercion_constraint(c) =>
            {
                if !name.starts_with(['@', '%']) {
                    let held = if val.is_proxy_value() {
                        self.auto_fetch_proxy(&val)?
                    } else {
                        val.deref_container()
                    };
                    if self.coercion_type_binds(c, &held)? == Some(false) {
                        return Err(self.type_check_binding_failure(c, &held));
                    }
                }
                None
            }
            other => other,
        };
        if let Some(constraint) = constraint
            && !name.starts_with('%')
            && !name.starts_with('@')
        {
            // A native scalar holds no type object: storing `Nil` or one
            // (`my int $x = 1; $x = Nil`) fails the unbox, as in rakudo,
            // instead of decaying to the native zero (#21396).
            // A bare `my MyByte $x;` (no initializer) seeds the slot instead.
            // Any other value is stored unboxed, or refused when it holds
            // another kind of native value (#23382).
            // The type of a term that names a `my int @v` is its elements'
            // (see `sigilless_aggregate_restore` below).
            if !is_bind
                && !scalar_bind
                && (!is_vardecl || has_explicit_initializer)
                && !(name.starts_with('\\') && Self::is_sigilless_assignable_aggregate(&val))
                && let Some(stored) = self.types.native_store_value(constraint, &val)
            {
                val = stored?;
            }
            if val.is_nil() && self.constraint_refuses_nil(constraint) {
                // A plain reassignment (not a `my` declaration at all) or a `my`
                // declaration whose explicit initializer evaluated to Nil is a
                // genuine failing assignment, not a missing initializer — only a
                // bare `my Foo $x;` with NOTHING written for its initializer gets
                // the MissingInitializer treatment below.
                if !is_vardecl || has_explicit_initializer {
                    let nominal =
                        loan_env!(self, nominal_type_object_name_for_constraint(constraint));
                    let reset_value = Value::package(Symbol::intern(&nominal));
                    return Err(self.type_check_assignment_failure(name, constraint, &reset_value));
                }
                // A subset (named or anon-from-`where`) whose base is `:D` does not
                // require an initializer — only an explicit `:D` smiley on the
                // declared type does. Skip when no initializer is required.
                if self.constraint_requires_initializer(constraint) {
                    return Err(RuntimeError::missing_initializer(constraint));
                }
            }
            // A Nil ASSIGNED to a typed scalar resets it to its type object
            // (`my Str $x = "a"; $x = Nil` leaves `$x === Str`). The reset must
            // happen in the STORE: a routine lexical's constraint is env-scoped
            // (`SetVarTypeScoped`), invisible to the read paths' global-map
            // probe — which deliberately leaves a genuinely-Nil `= Nil`
            // parameter default as Nil — so the stored value itself must carry
            // the type object. Binds keep the Nil (`:=` stores the value as
            // is), and an `is default(...)` value takes over the Nil read.
            if val.is_nil()
                && !is_bind
                && !scalar_bind
                && !stores_into_hooked_cell
                && constraint != "Nil"
                && self.var_default(name).is_none()
            {
                // `constraint` is the variable's own declared constraint (or
                // its attribute's), which the by-name read inside
                // `typed_scalar_nil_seed_value` would only fetch -- and copy --
                // again.
                val = self.typed_scalar_nil_seed_value_with_base(constraint, None);
            } else {
                // A `:=` bind stores a `ContainerRef` cell (e.g. `my Offset $o := @a[$i]`
                // aliases the array element). The type constraint applies to the
                // *contained* value, so deref the cell before matching -- otherwise the
                // check inspects the container itself and reports the bogus "got Any".
                // Only the (rare) bind path derefs; the common assignment path borrows
                // `val` directly with no clone.
                let binding = is_bind || scalar_bind;
                let bind_derefed = if binding && val.is_proxy_value() {
                    // A typed bind checks the Proxy's current value, but must
                    // still install the Proxy itself as the new container.
                    // `Mu` accepts anything, so Rakudo never looks at the
                    // value there: `my Mu $x := Proxy.new(...)` does not FETCH
                    // (AttrX::Mooish binds its AttrProxy to `my Mu $attr-var`).
                    if constraint == "Mu" {
                        None
                    } else {
                        Some(self.auto_fetch_proxy(&val)?)
                    }
                } else {
                    binding.then(|| val.deref_container())
                };
                let check_val = bind_derefed.as_ref().unwrap_or(&val);
                // A plain `int`/`str`/`num` constraint met by a value already
                // carrying that tag: the match, the coercion and the native
                // wrap below are all the identity for it (the proof is
                // `native_typed_store_is_identity`'s, minus the slot's baked
                // constraint, which this path reads from the env instead), and
                // `TypeCheck` does not vouch native declarations, so
                // `decl_typechecked` never spares them. ~420 instructions per
                // `my int $x = ...` (#12151).
                let native_identity = !binding
                    && matches!(
                        (constraint, val.view()),
                        ("int" | "int64", ValueView::Int(_))
                            | ("str", ValueView::Str(_))
                            | ("num" | "num64", ValueView::Num(_))
                    )
                    && self.types.subsets_keep_core_names();
                // A sized native int (`int32`, `uint8`, ...) admits every
                // `Int` (the general checker's `is_native_int_type` arm) and
                // coerces it to itself; only the overflow wrap below changes
                // it. The generic match was ~2.3k instructions per store in a
                // C-port's `int32` arithmetic (Timezones::ZoneInfo, #15079).
                let native_int_store = native_identity
                    || !binding
                        && matches!(val.view(), ValueView::Int(_))
                        && crate::runtime::native_types::is_native_int_type(constraint)
                        && self.types.subsets_keep_core_names();
                // A sigilless alias of a typed `@`/`%` variable carries the
                // variable's *element* type (`alias_param_declared_type`), so
                // its element stores are checked through the alias; storing
                // the Array/Hash itself back into the name after
                // `SigillessAggregateStore` filled it (which checked each
                // element) is not a scalar store of that type (#20802).
                let sigilless_aggregate_restore = !binding
                    && name.starts_with('\\')
                    && Self::is_sigilless_assignable_aggregate(check_val);
                if !native_int_store
                    && !decl_typechecked
                    && !sigilless_aggregate_restore
                    && (!check_val.is_nil() || binding)
                    // A subset's `where` that throws raises its exception.
                    && !self.declared_type_accepts(constraint, check_val)?
                {
                    // An `is rw` parameter names the caller's container: its
                    // own type, when it refuses the value, is the one reported.
                    if !binding
                        && !is_vardecl
                        && let ValueView::ContainerRef(cell) = self.locals[idx].view()
                        && crate::value::lookup_cell_constraint_unless_trivial(&cell)
                            .is_some_and(|c| c.assign_to.is_some())
                    {
                        let cell = cell.clone();
                        self.coerce_container_cell_store(&cell, check_val.clone())?;
                    }
                    return Err(if binding {
                        self.type_check_binding_failure(constraint, check_val)
                    } else {
                        self.type_check_assignment_failure(name, constraint, check_val)
                    });
                }
                // The adjacent `TypeCheck` that vouched for the value
                // (`decl_typechecked`) already ran this coercion on it as its
                // last step, and stored the result we just popped.
                if !(native_int_store
                    || decl_typechecked
                    || val.is_nil()
                    || binding && val.is_proxy_value())
                {
                    val = if binding || name.starts_with(['@', '%']) {
                        loan_env!(self, try_coerce_value_for_constraint(constraint, val))?
                    } else {
                        self.coerced_item(constraint, val)?
                    };
                }
                // Wrap native integer values on assignment (overflow wrapping).
                // A vouched-for declaration is never native: `TypeCheck`'s
                // native arms validate and return without vouching.
                if !native_identity && !decl_typechecked {
                    val = Self::wrap_native_int_by_constraint(constraint, val)?;
                }
            }
        } else if !is_bind
            && !is_rebind
            && !is_constant
            && !scalar_bind
            && !param_raw_bind
            && !stores_into_proxy
            && !stores_into_hooked_cell
            && (!is_vardecl || has_explicit_initializer)
        {
            // Untyped scalar: assigning Nil resets it to the default type
            // object Any (`$x = Nil` / `my $x = Nil` leave `$x === Any`,
            // S02-types/nil.t 21). Only a declaration WITHOUT an explicit
            // initializer keeps the synthesized-Nil path — that default is
            // load-bearing across the compiler's shadow-slot/closure-cell
            // machinery (PLAN 8.5 step 3). Bind/rebind, constant, and raw
            // parameter stores keep their RHS value, including the native
            // null that NQP uses for a missing hash key. The reset guard is a
            // no-op for `@`/`%` containers and internal temps.
            val = self.reset_nil_untyped_scalar(name, val);
        }
        if !name.starts_with('@') && !name.starts_with('%') && !name.starts_with('&') {
            self.check_scalar_attr_where_on_assign(name, &val)?;
        }
        // Only enforce sigilless-readonly when this is NOT a new variable
        // declaration (my $x = ...).  A `my` decl creates a fresh variable
        // that shadows the sigilless one, so it must not be blocked. Skipped
        // outright when no `__mutsu_sigilless_*` key has ever been created, so a
        // program with no sigilless/`:=` binding pays no `format!` per store.
        if !is_vardecl
            && self.sigilless_slot_readonly_marked(code, idx)
            && let Some(alias_sym) = code.alias_sym(idx)
            && !matches!(
                self.env().get_sym(alias_sym).map(Value::view),
                Some(ValueView::Str(_))
            )
        {
            return Err(RuntimeError::assignment_ro(None));
        }
        if !name.starts_with('@') && !name.starts_with('%') && !name.starts_with('&') {
            loan_env!(self, reset_atomic_var_key(name));
        }
        // When rebinding a variable (`$x := expr`), remove any existing
        // bind pairs where this slot was the source. Rebinding replaces the
        // binding, so previously derived readonly state must stop tracking it
        // too; the new source's readonly state is installed below, and a bind
        // to an immutable value already installed its own above.
        if is_rebind {
            // ...except the marking THIS rebind just made above: `$v := 42`
            // binds `$v` to an immutable value, so a later `$v = 5` must die
            // ("Cannot assign to an immutable value"). Clearing it here undid
            // the bind's own decision and let the assignment through (#9277).
            // A bind to a bare type object (`$v := IB`, #9730) is the same
            // shape with a different wording and needs the same exception.
            if !self.lexicals.no_readonly_vars()
                && !bind_marks_immutable
                && !bind_marks_non_scalar_container
                && !bind_marks_type_object
            {
                self.lexicals.unmark_readonly(name);
            }
            if crate::env::sigilless_readonly_keys_possible() {
                let readonly_key = runtime::sigilless_readonly_key(name);
                self.env_mut().remove_sym(readonly_key);
            }
            // A rebind re-points THIS name, so it also leaves whatever it was
            // bound to: drop the pairs where it is the target and its own
            // FORWARD alias (`alias::z = y` from `my $z := $y`). Otherwise the
            // alias-chain walk after the store writes the new binding into the
            // old source (`$z := 5` turned `$y` into 5, #9357). A rebind whose
            // source is a variable re-records its forward alias just below
            // (the `bind_source` arm).
            self.local_bind_pairs
                .retain(|&(source, target)| source != idx && target != idx);
            if crate::env::closure_meta_keys_possible()
                && let Some(sym) = code.alias_sym(idx)
            {
                self.env_mut().remove_sym(sym);
            }
            // Also remove env-based aliases that point TO this variable, so
            // GetLocal alias-following doesn't read the new value -- and the
            // aliaser's own readonly marks, which were only true BECAUSE it
            // aliased this (now stale) binding: both the sigilless-readonly
            // env marker (`readonly_kind` propagation's boolean companion)
            // and the `readonly_vars` kind that propagation copied
            // (`mark_readonly_with(name, kind)`, a few dozen lines above this
            // store's own version of it). Leaving either behind orphaned the
            // aliaser from its alias: the aliaser's OWN next `:=` rebind hit
            // the sigilless-readonly check's signal for "bound to a bare
            // value with no alias" (readonly-but-no-Str-alias) and was
            // wrongly refused, even though the rebind was a legitimate
            // replacement (#9730, `roast/S12-class/mro-6e.t`).
            let mut aliases_to_remove = Vec::new();
            let prefix = "__mutsu_sigilless_alias::";
            for (k, v) in self.env().iter() {
                if let Some(var_name) = k.strip_prefix_str(prefix)
                    && let ValueView::Str(target) = v.view()
                    && target.as_str() == name
                {
                    aliases_to_remove.push((
                        *k,
                        runtime::sigilless_readonly_key(&var_name),
                        var_name,
                    ));
                }
            }
            for (alias_key, readonly_key, var_name) in aliases_to_remove {
                self.env_mut().remove_sym(alias_key);
                self.env_mut().remove_sym(readonly_key);
                self.lexicals.unmark_readonly(&var_name);
            }
        }
        if let Some(source_name) = bind_source {
            let alias_key = runtime::sigilless_alias_key(name);
            let mut resolved_source = self.resolve_sigilless_alias_source_name(&source_name);
            if resolved_source != source_name
                && (bind_source_slot
                    .is_some_and(|slot| self.bound_name_is_another_slot(code, slot))
                    || self.alias_outlives_its_source(
                        code,
                        bind_source_slot,
                        &source_name,
                        &resolved_source,
                    ))
            {
                resolved_source.clone_from(&source_name);
            }
            // The write path walks `__mutsu_sigilless_alias::<name>` hop by hop, so
            // recording the *immediate* source keeps every intermediate name on the
            // path. Pre-resolving straight to the chain's root skips them, and an
            // `is rw` parameter is itself an alias of the caller's variable: in
            // `sub f($x is rw) { my $c := $x; $c = 3 }` the source `x` resolved to
            // the caller's `v`, a name with no slot in this frame, so neither `$x`
            // nor the caller was ever updated. Redirect only when the immediate
            // source really is a local here; otherwise keep the resolved root, as
            // before (the walk reaches it either way).
            let alias_target = if source_name != resolved_source
                && code.locals.iter().any(|n| n == &source_name)
            {
                source_name.clone()
            } else {
                resolved_source.clone()
            };
            self.note_alias_record_write(Symbol::intern(name), alias_key);
            self.env_mut()
                .insert_sym_noting(alias_key, Value::str(alias_target));
            // Binding aliases the source, so the target inherits its readonly-ness:
            // `sub f($ro) { my $c := $ro; $c = 3 }` is an assignment to a readonly
            // variable, exactly as `$ro = 3` would be. Writing an unconditional
            // `False` here made the alias writable and silently dropped the store.
            // (The SetGlobal bind path already propagates this.)
            let source_kind = self.source_readonly_kind(&resolved_source);
            let readonly_key = runtime::sigilless_readonly_key(name);
            // The marker is for a sigilless term only: a callee's assignment to
            // a variable of its own that has this one's name would find it
            // through the env (#25620). `$x` has its mark in the registry,
            // which tells the variables apart.
            if source_kind.is_some() && name.starts_with(crate::term_names::TERM_PREFIX) {
                self.env_mut().insert_sym_noting(readonly_key, Value::TRUE);
            } else if crate::env::sigilless_readonly_keys_possible()
                && self.env().contains_key_sym(readonly_key)
            {
                // A writable bind must not inherit an earlier same-named
                // binding's marker, but it must not CREATE one either. Every
                // reader of this key tests for `Bool(true)` specifically
                // (`name_is_readonly_binding_for`, `CheckReadOnly`,
                // `exec_capture_var_cell_op`), so a stored `False` and an absent
                // key are the same answer -- while the `False` additionally
                // armed the monotonic `SIGILLESS_READONLY_KEY_SEEN` latch for
                // the rest of the process.
                //
                // That latch gates `name_is_readonly_binding_for`, which every
                // `++`/`--`/`OP=` and every `CheckReadOnly` consults, each miss
                // costing a `format!`ed, `Symbol::intern`ed env probe. So one
                // ordinary `my $x := $y` -- a binding that is not readonly at
                // all, and whose marker was `False` -- taxed every
                // read-modify-write in the program. Writing the key only when it
                // is genuinely `True` leaves a program that never bound a
                // readonly name paying nothing.
                self.env_mut().remove_sym(readonly_key);
            }
            if let Some(kind) = source_kind {
                self.lexicals.mark_readonly_with(name, kind);
            }
            self.lexicals.mark_sigilless_alias_seen();
            if is_vardecl
                && resolved_source == "_"
                && self.bind_own_topic(code, idx, name, bind_source_slot, &val)
            {
                return Ok(());
            }
            // Create a shared ContainerRef for cross-scope binding (source in
            // outer call frame) OR same-scope rebinding (`:=` on existing vars).
            // ContainerRef ensures bidirectional container sharing: writing to
            // either variable updates both, matching Raku's binding semantics.
            // The topic (`_`) and the arg pseudo-vars are a fresh per-call binding
            // on EVERY routine frame (see the `is_routine` reset in
            // `vm_call_named_inner.rs`), not a genuine lexical any one ancestor
            // frame "owns" — so `contains_key` is trivially true for almost every
            // frame on the stack. Treating that as "the source lives in an outer
            // frame" made a plain `my $ex := $_;` (as `Test.rakumod`'s `throws-like`
            // does inside its `CATCH { default { ... } }`) promote `_` itself to a
            // shared `ContainerRef` cell and splice that cell into EVERY ancestor
            // frame's own saved env below — permanently corrupting an unrelated
            // caller's topic with the bound value. A `:=` bind only needs to
            // capture `_`'s CURRENT referent in the target name; `_` itself must
            // never be promoted or written back into any ancestor frame.
            let is_percall_pseudo_var = matches!(resolved_source.as_str(), "_" | "@_" | "%_" | "!");
            // A `__mutsu_bind_index_ref_N` source is excluded for the reason
            // given at `synthetic_index_source`: it denotes nothing of its own,
            // so there is no "source variable" for an ancestor frame to own —
            // and the tag is numbered per COMPILATION UNIT, so two unrelated
            // routines routinely mint the same name. Chained call envs then let
            // a callee's lookup find a CALLER's temp under it, and this
            // promotion adopted that stale cell as the bind's container: a
            // rebind (`$root := $root{$k}`) silently kept naming the container
            // the key was looked up in instead of the deferred entry, so a
            // recursive path-walking routine descended into itself one step per
            // path element (Config::TOML's `pwd`, #7539). Only frames that
            // chain env at all could hit it, which is why the same routine
            // behaved correctly with a signature of plain scalars (those take
            // the slot-only light call path).
            let source_in_same_scope = crate::vm::vm_local_cell_adoption::bind_source_local_slot(
                code,
                bind_source_slot,
                &resolved_source,
            )
            .is_some();
            // A class/role body statement runs as its own chunk through
            // `run_nested`, which starts with an empty `call_frames`: the
            // enclosing scope's `my $z` is then visible only through `env`, so
            // no saved frame env can vouch for it. It is still an outer
            // lexical, and `class E { my $w := $z }` must share its cell, or
            // the alias degrades to a by-name write that a later `$z = 5`
            // never reaches (#11086).
            let source_in_enclosing_decl_scope = !self.lexicals.nested_capture_owners.is_empty()
                && !source_in_same_scope
                && self.env().contains_key(&resolved_source);
            // A file-scope lexical of the running routine's own compunit (a
            // module routine reading its module's `my`) is an outer variable
            // too, but no frame env vouches for it: it lives only in the
            // compunit's lexical store (#11797).
            let source_in_unit_store = !source_in_same_scope
                && !is_percall_pseudo_var
                && !synthetic_index_source
                && self.unit_lexical_slot(&resolved_source, None).is_some();
            let source_in_outer_frame = !is_percall_pseudo_var
                && !synthetic_index_source
                && (source_in_enclosing_decl_scope
                    || source_in_unit_store
                    || self
                        .call_frames
                        .iter()
                        .any(|f| f.saved_env.contains_key(&resolved_source)));
            // `my @a := @$n` deref-bind (Slice 2c): the parser conflates `@$n`
            // (deref of a scalar `$n` that holds an array by reference) with the
            // array variable `@n`. When no `@n`/`%n` container value exists at
            // runtime but a same-named scalar holds a shared `ContainerRef` cell
            // (a value-alias `my $n = @z` — Slice 2a), bind to THAT cell so `@a`
            // shares the very container `$n`/`@z` references, not a fresh copy.
            // Gate on the runtime value of `@n` (not its presence in the
            // function-wide `code.locals`, which a `my @n` in a *sibling* block
            // would spuriously satisfy via `source_in_same_scope`).
            let source_resolves_to_container = matches!(
                self.env().get(&resolved_source).map(Value::view),
                Some(ValueView::Array(..) | ValueView::Hash(..) | ValueView::ContainerRef(_))
            );
            let scalar_source: Option<String> = if source_resolves_to_container {
                None
            } else {
                resolved_source
                    .strip_prefix(['@', '%'])
                    .filter(|bare| {
                        matches!(
                            self.env().get(bare).map(Value::view),
                            Some(ValueView::ContainerRef(_))
                        )
                    })
                    .map(str::to_string)
            };
            let effective_source = scalar_source
                .clone()
                .unwrap_or_else(|| resolved_source.clone());
            // Frame-ownership gate for the ancestor-frame splice below. MUST be
            // read here, before either bind branch writes the shared container
            // into the env under the source's name — that write would make the
            // own-tier half of the test trivially true. See
            // `bind_source_is_own_frame_lexical`.
            let resolved_source_is_own_lexical = self.bind_source_is_own_frame_lexical(
                code,
                &source_name,
                &resolved_source,
                bind_source_slot,
            );
            let effective_source_is_own_lexical = if effective_source == resolved_source {
                resolved_source_is_own_lexical
            } else {
                self.bind_source_is_own_frame_lexical(
                    code,
                    &source_name,
                    &effective_source,
                    bind_source_slot,
                )
            };
            // For a deref-bind via a promoted scalar (`my @a := @$n` / `my %h :=
            // %$m`, Slice 2c), the sigilless alias set above points at the
            // sigil'd source (`@n`/`%m`) which has no container value — only the
            // bare scalar (`n`/`m`) holds the shared cell. Redirect the alias to
            // that effective source so a later element write (`@a[0]=`, `%h<k>=`,
            // which resolves the target *through* the alias) reaches the shared
            // cell rather than autovivifying a fresh, detached container.
            if scalar_source.is_some() {
                self.env_mut()
                    .insert_sym_noting(alias_key, Value::str(effective_source.clone()));
                self.lexicals.mark_sigilless_alias_seen();
            }
            // Whole-container `:=` bind (`my @b := @a`, `my %h2 := %h`,
            // `my $ref := @a`): share a single `ContainerRef` cell between the
            // source and target so mutations through either alias (push,
            // element assignment) are observed by both, as in Raku. Without
            // this the two slots only share the inner `Arc`, and a COW mutation
            // (`.push`) detaches them. (Mirrors the element-bind cell pattern in
            // the index-assign path; the cell IS the alias so no
            // `local_bind_pairs` entry is recorded.)
            let val_is_container = matches!(
                val.view(),
                ValueView::Array(..) | ValueView::Hash(..) | ValueView::ContainerRef(_)
            );
            if val_is_container
                && (source_in_same_scope || source_in_outer_frame || scalar_source.is_some())
                && !name.starts_with('&')
            {
                // Reuse the source's existing cell if it already has one (so a
                // third alias `my @c := @b` joins the same cell); otherwise wrap
                // the bound value in a fresh cell. ADR-0024: also check the
                // mainline capture store — an intervening frame's own
                // identically-named local can shadow the source in the plain
                // `env` lookup right above (see `mainline_lexical_cell`).
                let source_is_attr_slot =
                    crate::vm::vm_local_cell_adoption::bind_source_is_attr_slot(
                        code,
                        bind_source_slot,
                        &effective_source,
                    );
                let cell = match val.view() {
                    ValueView::ContainerRef(arc) => arc.clone(),
                    // The attribute's own container, read through its slot:
                    // a by-name probe would find a caller's binding.
                    _ if source_is_attr_slot => {
                        crate::gc::Gc::new(crate::value::ContainerCell::new(val.clone()))
                    }
                    // A variable of this frame has its cell in its slot, which
                    // no env tier mirrors: the caller's `$l` in the slot of
                    // `$p is rw`.
                    _ => match crate::vm::vm_local_cell_adoption::bind_source_local_slot(
                        code,
                        bind_source_slot,
                        &effective_source,
                    )
                    .and_then(|slot| self.locals.get(slot))
                    .filter(|held| held.is_container_ref())
                    .or_else(|| {
                        // Not a caller's variable of the name, when the code
                        // means the one of its own file or package.
                        self.env().get(&effective_source).filter(|shown| {
                            !effective_source.starts_with(['@', '%'])
                                || shown.deref_container().same_binding(&val)
                                || !self.names_own_container(&effective_source, &val)
                        })
                    })
                    .map(Value::view)
                    {
                        Some(ValueView::ContainerRef(arc)) => arc.clone(),
                        _ => self
                            .mainline_lexical_cell(&effective_source)
                            .unwrap_or_else(|| {
                                crate::gc::Gc::new(crate::value::ContainerCell::new(val.clone()))
                            }),
                    },
                };
                // A source that holds a binding cell (`binding_cell_of`, #9237)
                // is bound through to its container: the new name aliases the
                // container, not the source's binding, so a later rebind of the
                // source (`$src := ...` re-seats the binding cell's content)
                // leaves it alone (#11797). The source itself keeps the binding
                // cell wherever it is recorded below.
                let source_binding_cell =
                    Self::binding_cell_of(&Value::container_ref(cell.clone()))
                        .map(|_| Value::container_ref(cell.clone()));
                let cell = match innermost_container(Value::container_ref(cell.clone())).view() {
                    ValueView::ContainerRef(inner) => inner.clone(),
                    _ => cell,
                };
                // A bound `@`/`%` variable adopts the *source* container's
                // declared element/key type, not its own (`my Int %a; my Cool
                // %b := %a` ⇒ `%b.of` is `Int`). Propagate the inner container's
                // embedded type metadata to this variable's constraint (same as
                // the typed-bind propagation at the end of the slow path, which
                // the early return below skips).
                if name.starts_with('@') || name.starts_with('%') {
                    let inner = cell
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner)
                        .clone();
                    // Untyped source: `None` clears any declared constraint
                    // inherited from this variable's own declaration so it does
                    // not over-constrain the shared container.
                    let constraint = self.types.bound_container_constraint(name, &inner);
                    let decl = self.bind_store_decl(code, idx, is_vardecl);
                    self.loan_env_for(|i| i.set_var_bound_type_constraint(decl, name, constraint));
                }
                // `my Array $a; my $r := $a`: `$r = 5` is checked as `$a = 5` is.
                if !effective_source.starts_with(['@', '%', '&'])
                    && crate::value::attr_twigil_base(&effective_source).is_none()
                    && crate::value::lookup_container_constraint(&cell).is_none()
                    && let Some(ty) =
                        self.bind_source_scalar_type(code, bind_source_slot, &effective_source)
                {
                    let display = format!("${}", effective_source.trim_start_matches('$'));
                    crate::value::register_container_constraint_named(&cell, &ty, &display);
                }
                let container = Value::container_ref(cell);
                // What the SOURCE's own stores hold: its binding cell when it
                // has one, else the shared container.
                let source_container = source_binding_cell.unwrap_or_else(|| container.clone());
                self.locals[idx] = container.clone();
                if let Some(source_idx) = crate::vm::vm_local_cell_adoption::bind_source_local_slot(
                    code,
                    bind_source_slot,
                    &effective_source,
                ) {
                    self.locals[source_idx] = source_container.clone();
                    self.flush_local_to_env(code, source_idx);
                }
                // A closure's captured variable holds the container already, and
                // the names below are the caller's (#25620).
                if !self.captures_container(code, &effective_source, &container) {
                    self.set_env_with_main_alias(&effective_source, source_container.clone());
                    // Propagate the shared cell into saved call frames so the
                    // binding survives method returns (env restore) without
                    // reverting to a stale value (same as the scalar path below).
                    // See `propagate_bind_to_ancestor_frames`'s doc comment for
                    // what actually carries the binding across the call chain.
                    // The variable of the routine's own package or file is no
                    // calling frame's.
                    let source_is_no_callers = effective_source_is_own_lexical
                        || self.names_own_container(&effective_source, &source_container);
                    self.propagate_bind_to_ancestor_frames(
                        &effective_source,
                        source_is_no_callers,
                        &source_container,
                    );
                }
                self.mirror_bound_slot(code, idx, name, container.clone());
                self.flush_local_to_env(code, idx);
                return Ok(());
            }
            // Record local-slot binding pair for write propagation.
            // Only record if the source is also a local in the same code unit,
            // so cross-scope name collisions do not cause spurious propagation.
            if is_vardecl
                && source_in_same_scope
                && let Some(source_idx) = code.locals.iter().position(|n| n == &resolved_source)
                && source_idx != idx
                && !self.local_bind_pairs.contains(&(source_idx, idx))
            {
                // A declaration in a loop body re-runs per iteration; one pair
                // per (source, target) is enough.
                self.local_bind_pairs.push((source_idx, idx));
            }
            // Only use ContainerRef for same-scope rebind when the value is a
            // simple scalar (not a type object, array, hash, etc.)
            // A `Package` (type object) is NOT excluded here, unlike the
            // other reference-ish shapes. This whole branch runs only for a
            // bind whose source is a VARIABLE (`bind_source`), and an
            // uninitialized scalar holds its type object -- `my $a` holds
            // `Any`, `my Int $c` holds `Int`. Treating that as "not a simple
            // scalar" skipped the cell promotion, so the alias bound the bare
            // type object and every write through it was refused as a store
            // into an immutable package: `my $a; my \x := $a; x = 5` died
            // where raku assigns, and `my Int $c; my \x := $c; x = "s"` gave
            // `X::Assignment::RO` instead of a type-check failure. Binding a
            // type object LITERAL (`my \x := Int`) is a different shape --
            // no source variable, so `bind_source` is `None` and it never
            // reaches here; it stays correctly immutable.
            // `my &c := $x` shares the container of `$x`, as `$y := $x` does.
            let code_bound_to_scalar = name.starts_with('&')
                && !resolved_source.starts_with(['@', '%', '&', '\\', '!', '.', '*'])
                && !self.name_is_readonly_binding_for(&resolved_source, None);
            let val_is_simple_scalar = !matches!(
                val.view(),
                ValueView::Array(..) | ValueView::Hash(..) | ValueView::Sub(..)
            )
                // `&c` names a variable here: a routine's name is no source.
                || resolved_source.starts_with('&')
                || code_bound_to_scalar;
            // A same-scope DECLARATION bind (`my $t := $s`, `my \x := $s`) of a
            // plain scalar used to fall through to the `local_bind_pairs` slot
            // pair above, which is frame-local: it reconciles the two slots
            // inside the declaring frame only. So `$t = 42` written from a
            // stored closure landed on the closure's own by-name copy (the
            // alias read back as 42 while the source stayed unchanged), and a
            // read of `$t` inside a closure saw the value frozen at capture
            // time. The `is_rebind` twin one line up already promotes the pair
            // to a shared `ContainerRef` cell and gets every one of those
            // shapes right, so the declaration form takes the same route.
            // `is_percall_pseudo_var` is excluded for the reason spelled out at
            // its definition: `my $ex := $_` must capture the topic's current
            // referent, never promote `_` itself into a shared cell.
            let decl_bind_same_scope_scalar = is_vardecl
                && source_in_same_scope
                && val_is_simple_scalar
                && !is_percall_pseudo_var;
            // A package-qualified source (`my $r := $P::v`) that already lives
            // in a shared cell (`DeclareOurScalar`) is bound to THAT cell, so
            // the cell's declared constraint checks every write through the
            // alias (ADR-0042). Without this the alias fell through to the
            // by-name sigilless-alias write, which replaced the package entry
            // with the raw value: `$r = "a"` slipped past `our Int $v`, and
            // the cell (and with it the constraint) was gone for good (#10411).
            //
            // The same holds for an unqualified DECLARATION bind whose source
            // this frame reaches only by name, already celled by the frame that
            // owns it: a class body's `my $w := $z` runs as its own chunk, and
            // the class registration boxes the declaring frame's `$z` before
            // the body runs; a role body's is deferred to composition, and the
            // role registration boxed `$z` at declaration time. Binding to that
            // cell keeps `$w`, `$z` and the methods that capture `$w` on one
            // container (#10682, #11087); the by-name alias fallback only
            // forwarded writes and left reads stale.
            //
            // So does a later bind (`my $w; $w := $z`) of a variable that a
            // closure captured from a routine that has returned (#25641).
            let env_source_cell = !source_in_same_scope
                && val_is_simple_scalar
                && !is_percall_pseudo_var
                && !synthetic_index_source
                && (is_vardecl
                    || is_rebind
                    || crate::qualified::is_qualified(Symbol::intern(&resolved_source)))
                && self
                    .env()
                    .get(&resolved_source)
                    .is_some_and(Value::is_container_ref);
            // A raw/rw parameter bound to a caller variable that no saved frame
            // env vouches for (a mainline lexical on the call that first reaches
            // it): the binder already minted the shared cell for the caller's
            // variable and installed it under its name, and the parameter is a
            // sigilless alias of that name. Binding something to the parameter
            // (`$!attr := $param`) must join that cell, or the bound name keeps
            // a snapshot the caller's variable never sees (#15708).
            let param_alias_cell = !source_in_same_scope
                && val_is_simple_scalar
                && !is_percall_pseudo_var
                && !synthetic_index_source
                && resolved_source != source_name
                && self
                    .env()
                    .get(&resolved_source)
                    .is_some_and(Value::is_container_ref);
            if (source_in_outer_frame
                || (is_rebind && source_in_same_scope && val_is_simple_scalar)
                || decl_bind_same_scope_scalar
                || env_source_cell
                || param_alias_cell)
                && !name.starts_with('@')
                && !name.starts_with('%')
                && (!name.starts_with('&')
                    || resolved_source.starts_with('&')
                    || code_bound_to_scalar)
            {
                // Reuse the source's existing cell when it already has one, so a
                // further bind joins the same cell instead of minting a rival.
                // Reading the source derefs its cell, so `val` is the plain value
                // and the `ContainerRef` arm below cannot catch this: without the
                // lookup, `my $c := $x; my $d := $c` gave `$d` a fresh cell and cut
                // it off from `$x`'s, so a write through `$d` never reached `$x`
                // (nor, for an rw param, the caller). Mirrors the whole-container
                // bind path, which already reuses the source cell.
                // A source that is a variable of this frame (it has a slot here)
                // keeps its cell in that slot or in this frame's own overlay:
                // the rest of the env chain holds its callers, whose
                // same-named variable is another binding. Taking that cell
                // aliased the two -- under recursion, a method's `$!t` with
                // the outer invocant's attribute, which the write-back then
                // stored into the inner object (#12478).
                let source_local = crate::vm::vm_local_cell_adoption::bind_source_local_slot(
                    code,
                    bind_source_slot,
                    &resolved_source,
                );
                let source_is_frame_local = source_local.is_some();
                // A cell found by name can be the one of an enclosing scope's
                // variable, which the source hides (`my $v; sub g { $v }; {
                // my $v = 5; my $q := $v }`): its slot holds it.
                let of_shadowed =
                    |this: &Self, cell: &crate::gc::Gc<crate::value::ContainerCell>| {
                        source_local.is_some_and(|slot| {
                            this.container_of_shadowed_slot(
                                code,
                                slot,
                                &Value::container_ref(cell.clone()),
                            )
                        })
                    };
                // The source is a variable of an inner scope: the entries under
                // its name (env, the compunit's store) are the outer one's, and
                // `flush_local_to_env` mirrors the slot where a reader needs it.
                let hides_outer = source_local.is_some_and(|slot| {
                    code.locals_sym.get(slot).is_some_and(|&sym| {
                        code.local_slots_of(sym)
                            .iter()
                            .any(|&other| (other as usize) < slot)
                    })
                });
                let hides_stored = hides_outer
                    && self
                        .mainline_lexical_cell(&resolved_source)
                        .is_some_and(|cell| of_shadowed(self, &cell));
                let source_cell = crate::vm::vm_local_cell_adoption::bind_source_local_slot(
                    code,
                    bind_source_slot,
                    &source_name,
                )
                .and_then(|s| match self.locals[s].view() {
                    ValueView::ContainerRef(arc) => Some(arc.clone()),
                    _ => None,
                })
                .or_else(|| {
                    let env_entry = if source_is_frame_local {
                        self.env().overlay_get(&resolved_source)
                    } else {
                        self.env().get(&resolved_source)
                    };
                    match env_entry.map(Value::view) {
                        Some(ValueView::ContainerRef(arc)) if !of_shadowed(self, &arc) => {
                            Some(arc.clone())
                        }
                        _ => None,
                    }
                })
                // ADR-0024: an intervening frame's own identically-named
                // local (e.g. a raw-captured constructor parameter that
                // happens to share a mainline lexical's bare name) can
                // shadow the source in both lookups above; fall back to
                // the mainline capture store before minting a
                // disconnected cell.
                .or_else(|| {
                    (!hides_stored)
                        .then(|| self.mainline_lexical_cell(&resolved_source))
                        .flatten()
                });
                // A source that holds a binding cell (`binding_cell_of`, #9237)
                // is bound through to its container: the new name aliases the
                // container, not the source's binding, so a later rebind of the
                // source leaves it alone. The source's own slot and env entry
                // keep the binding cell -- they already reach this container.
                let source_cell = source_cell.map(|arc| {
                    match innermost_container(Value::container_ref(arc.clone())).view() {
                        ValueView::ContainerRef(inner) => inner.clone(),
                        _ => arc,
                    }
                });
                // The source's binding cell can live in its own slot, in the
                // compunit's lexical store (a mainline lexical a named sub
                // reads, ADR-0024) or in an env tier; wherever it is, the bind
                // leaves it there (#11797).
                let source_keeps_binding_cell =
                    crate::vm::vm_local_cell_adoption::bind_source_local_slot(
                        code,
                        bind_source_slot,
                        &resolved_source,
                    )
                    .is_some_and(|s| Self::binding_cell_of(&self.locals[s]).is_some())
                        || self
                            .unit_lexical_slot(&resolved_source, None)
                            .is_some_and(|slot| Self::binding_cell_of(&slot).is_some())
                        || self
                            .env()
                            .get(&resolved_source)
                            .is_some_and(|slot| Self::binding_cell_of(slot).is_some());
                // A scalar attribute (`my $x := $!t`) lives on its invocant:
                // the bind aliases the attribute's own cell there, and the
                // binding is not published under `!t` in any env tier. A
                // callee's code reads `$!t` of ITS invocant, and an env entry
                // of this frame's would shadow that for every frame called
                // from here (#12478).
                let attr_home_cell = if !resolved_source.starts_with(['@', '%', '&'])
                    && !val.is_container_ref()
                    && let Some((bare, _)) = crate::value::attr_twigil_base(&resolved_source)
                {
                    self.try_promote_attr_container_named(code, bare)
                } else {
                    None
                };
                let source_is_attr_home = attr_home_cell.is_some();
                let container = match (val.view(), source_cell) {
                    _ if let Some(cell) = attr_home_cell => cell,
                    // `val` can be the source's binding cell itself (a
                    // `WrapVarRef` of a mainline lexical carries the raw cell):
                    // bind to the container behind it, as `source_cell` does.
                    (ValueView::ContainerRef(_), _) => innermost_container(val.clone()),
                    (_, Some(arc)) => {
                        // A cell the source was boxed into without its declared
                        // type (promoted before the type was recorded) gets it
                        // here, so a write through the new alias is checked.
                        if crate::value::lookup_container_constraint(&arc).is_none()
                            && !resolved_source.starts_with(['@', '%'])
                            && let Some(ty) = self.bind_source_scalar_type(
                                code,
                                bind_source_slot,
                                &resolved_source,
                            )
                        {
                            let display = if resolved_source.starts_with(['$', '&']) {
                                resolved_source.clone()
                            } else {
                                format!("${}", resolved_source)
                            };
                            crate::value::register_container_constraint_named(&arc, &ty, &display);
                        }
                        Value::container_ref(arc)
                    }
                    _ => {
                        // A freshly minted cell must inherit the SOURCE
                        // variable's declared `of`-type: from here on the cell,
                        // not the name, is what every write to either alias
                        // reaches, so a name-keyed check would never run again
                        // for a write arriving from another frame (`my Int $a;
                        // my \x := $a; my &blk = sub { x = "s" }` used to
                        // assign through unchecked). This is the same
                        // constraint-belongs-to-the-container rule as ADR-0042,
                        // applied at the promotion site.
                        let fresh = val.clone().into_container_ref();
                        if let ValueView::ContainerRef(arc) = fresh.view()
                            && let Some(ty) = self.bind_source_scalar_type(
                                code,
                                bind_source_slot,
                                &resolved_source,
                            )
                        {
                            // Env keys drop the `$` for a scalar; the error text
                            // spells the variable the way the source does.
                            let display = if resolved_source.starts_with(['$', '@', '%', '&']) {
                                resolved_source.clone()
                            } else {
                                format!("${}", resolved_source)
                            };
                            crate::value::register_container_constraint_named(&arc, &ty, &display);
                        }
                        if let ValueView::ContainerRef(arc) = fresh.view() {
                            self.register_container_cell_default_for_name(&arc, &resolved_source);
                        }
                        // The same promotion, so `my $alias := $plain` hands an
                        // integer atomic a cell that says it is untyped (#12007).
                        self.mark_fresh_cell_declared_untyped(&fresh, &resolved_source);
                        fresh
                    }
                };
                // `&c` is another name of it: what reads `&c` must not take the
                // container for a code variable's own.
                if code_bound_to_scalar
                    && matches!(container.view(), ValueView::ContainerRef(cell)
                        if cell.descriptor_name().is_none())
                {
                    crate::value::name_container_cell(&container, &resolved_source);
                }
                self.locals[idx] = container.clone();
                // `my $alias := $src` binds the new name to `$src`'s Scalar,
                // so the alias is exactly as writable as that container: decide
                // the shared cell writable when the source is, as a fresh `my`
                // declaration does (`decide_declared_binding_writable`). A
                // nested routine writing `$alias` by name then asks the cell,
                // not the name-keyed registry, which may hold a caller's
                // same-named readonly parameter (ADR-11142 §2.3, #11539). A
                // readonly source (a parameter) is left undecided, so the
                // registry keeps refusing writes through its alias; a cell that
                // already carries a decision keeps it.
                if is_vardecl
                    && let ValueView::ContainerRef(cell) = container.view()
                    && cell.binding_decision().is_none()
                    && self.source_readonly_kind(&resolved_source).is_none()
                {
                    cell.set_binding_decision(None);
                }
                // Update source in locals if present
                if !source_keeps_binding_cell
                    && let Some(source_idx) =
                        crate::vm::vm_local_cell_adoption::bind_source_local_slot(
                            code,
                            bind_source_slot,
                            &resolved_source,
                        )
                {
                    self.locals[source_idx] = container.clone();
                    if !source_is_attr_home {
                        self.flush_local_to_env(code, source_idx);
                    }
                }
                // Carry the binding to wherever the SOURCE actually lives.
                //
                // When the source is a file-scope lexical of the running
                // routine's own compunit (or a mainline lexical it captured,
                // ADR-0024), that store IS the source's home: rebind it there
                // and do neither of the two by-name routes below. Both of them
                // would otherwise deposit this cell in an intervening CALLER's
                // env tier, where a same-named `my` of the caller's -- a
                // genuinely independent variable -- picks it up through the
                // `GetLocal` lazy-sync and the two become one container
                // (`t/free-var-bind-does-not-alias-caller-lexical.t`):
                //
                // * the bare `env` insert lands in this frame's own overlay,
                //   which the call-return merge copies into the caller's tier
                //   for every name that is not a callee local;
                // * the ancestor splice looks for the innermost frame whose
                //   `saved_env` owns the name in its own tier -- and a caller
                //   that re-declared the name has exactly such an entry, the
                //   `Nil` marker `exec_set_local_op_inner`'s redeclaration
                //   guard writes to say "this is a FRESH binding, do not
                //   inherit the outer cell". That marker means the opposite of
                //   what the splice reads it as.
                // * a closure's captured variable: its cell is the container
                //   already, and the names below are the caller's (#25620).
                if !source_keeps_binding_cell
                    && !source_is_attr_home
                    && !hides_outer
                    && !(source_local.is_none()
                        && self.captures_container(code, &resolved_source, &container))
                    && !self.unit_scope_lexical_bind(&resolved_source, &container)
                {
                    // Update source in env
                    self.env_mut()
                        .insert(resolved_source.clone(), container.clone());
                    // Propagate ContainerRef to all saved call frame envs so the
                    // binding survives method returns (env restore) and a later
                    // restore doesn't overwrite with stale values. See
                    // `propagate_bind_to_ancestor_frames`'s doc comment for what
                    // actually carries the binding across the call chain.
                    self.propagate_bind_to_ancestor_frames(
                        &resolved_source,
                        resolved_source_is_own_lexical,
                        &container,
                    );
                    // No ancestor frame is on the stack for a class-body
                    // chunk: the declaring frame's slot adopts the cell when
                    // the registration op drains the caller-var writeback.
                    if source_in_enclosing_decl_scope {
                        self.record_caller_var_writeback(&resolved_source);
                    }
                }
                // Propagate ContainerRef to aliased attribute locals (e.g., when
                // binding sigilless `$x`, also update `!x` so attribute writeback picks it up).
                let alias_key_for_target = runtime::sigilless_alias_key(name);
                if let Some(alias_target) =
                    self.env()
                        .get_sym(alias_key_for_target)
                        .and_then(|v| match v.view() {
                            ValueView::Str(s) => Some(s.clone()),
                            _ => None,
                        })
                    && let Some(alias_idx) =
                        code.locals.iter().rposition(|n| n == alias_target.as_str())
                    // A binding cell already reaches the container (#9237).
                    && Self::binding_cell_of(&self.locals[alias_idx]).is_none()
                {
                    self.locals[alias_idx] = container.clone();
                    self.flush_local_to_env(code, alias_idx);
                }
                self.mirror_bound_slot(code, idx, name, container.clone());
                // For `our` variables, persist ContainerRef in our_vars so that
                // subsequent method calls (e.g., get_x) see the binding.
                for (slot, qualified_name) in &code.our_locals {
                    if *slot == idx {
                        self.set_our_var(qualified_name.clone(), container.clone());
                        self.set_our_var(name.to_string(), container.clone());
                    }
                }
                self.flush_local_to_env(code, idx);
                if name == "_" {
                    // A nested closure can box an inline map/grep topic while
                    // its loop is running. The cell store still has to update
                    // the loop's source element before this early return.
                    self.note_rw_map_topic(&val);
                    self.write_topic_to_source_var(code, &val);
                }
                return Ok(());
            }
        }
        // Lazy sync: if the local is not a container but env has one (from a
        // cross-scope `:=` or Stash.BIND-KEY binding), adopt it so the
        // write-through below preserves shared container identity.
        // Skip for type objects and complex values, and for a declaration: a
        // fresh `my $a` in an inner block must not adopt the OUTER `$a`'s cell
        // (the one an escaping closure's capture promoted it to), or its
        // initializer is stored into -- and type-checked against -- the outer
        // variable (#9488).
        //
        // A slot-only local adopts only a container of its own frame's
        // overlay (`own_env_container_for_store`; List::Utils' `permute`).
        if !is_bind
            && !is_rebind
            && !is_vardecl
            && !self.locals[idx].is_container_ref()
            && !matches!(
                self.locals[idx].view(),
                ValueView::Package(_)
                    | ValueView::Array(..)
                    | ValueView::Hash(..)
                    | ValueView::Sub(..)
                    | ValueView::Instance { .. }
            )
            && let Some(container) = self.own_env_container_for_store(code, idx, name, name_sym)
        {
            self.locals[idx] = container;
        }
        // A declaration never writes through a READONLY cell the slot still
        // holds from an outer binding (`my $*H := Str` after the same frame
        // read the outer, bound `$*H`): it makes a fresh binding instead.
        let declares_over_readonly_cell = is_vardecl
            && matches!(
                self.locals[idx].view(),
                ValueView::ContainerRef(ref arc) if arc.is_readonly()
            );
        // A variable bound to another variable that holds a Proxy
        // (`my $p := $q`) shares `$q`'s cell, which holds the Proxy: the
        // assignment reaches the same STORE (#16306).
        let cell_held_proxy = match self.locals[idx].view() {
            ValueView::ContainerRef(_) => {
                let inner = self.locals[idx].deref_container();
                (inner.is_proxy_value()
                    && matches!(inner.view(), ValueView::Proxy { storer, .. } if !storer.is_nil()))
                .then_some(inner)
            }
            _ => None,
        };
        if !is_bind
            && !is_rebind
            && !scalar_bind
            && !is_vardecl
            && let Some(inner) = cell_held_proxy
        {
            if inner.is_proxy_var_object() {
                return Err(RuntimeError::readonly_variable());
            }
            loan_env!(self, assign_proxy_lvalue(inner, val))?;
            self.apply_pending_rw_writeback(code);
            return Ok(());
        }
        // Write through ContainerRef in slow path: update inner value
        if !is_bind
            && !is_rebind
            && !declares_over_readonly_cell
            && let ValueView::ContainerRef(arc) = self.locals[idx].view()
        {
            // Slice 2a: a `=`-array-shared scalar reassigned as a whole REPLACES
            // the slot (raku value semantics); drop the share and fall through to
            // the plain-replace path below instead of writing through the cell.
            let scalar = !name.starts_with('@') && !name.starts_with('%');
            if scalar && self.is_value_share_slot(name, Some(&self.locals[idx])) {
                self.clear_array_share_marker(name);
                // The env entry is the SHARED cell too. Detach it now: the
                // by-name write below would otherwise store through it into
                // the source, and a skipped one would leave env holding a
                // container the slot no longer does (ADR-0097 §15).
                self.env_mut().insert(name.to_string(), val.clone());
            } else {
                let arc = arc.clone();
                if scalar {
                    let normalized = val;
                    // The topic aliasing a `Scalar` (an element, a `$` variable)
                    // itemizes like any scalar store; aliasing a whole bare
                    // `@`/`%` container (`given @a { .=reverse }`) writes back raw.
                    // A `:=`-bound non-Scalar binding (ADR-0097 §19) has no
                    // Scalar to itemize into: the only whole store that
                    // reaches it is an identity restore (a hyper-func-op
                    // writeback re-storing what it read).
                    // So is the aggregate a term is bound to, which its STORE
                    // has already filled (`SigillessAggregateStore`): itemized,
                    // the variable behind the cell would hold one item.
                    val = if self.locals[idx].is_bound_decont_holder()
                        || arc.load().same_binding(&normalized)
                    {
                        normalized
                    } else if name == "_"
                        && crate::vm::vm_run_loop::topic_holds_scalar(&Value::container_ref(
                            arc.clone(),
                        ))
                    {
                        Self::itemize_scalar_store_value(normalized)
                    } else {
                        Self::itemize_scalar_store(name, normalized)
                    };
                    val = self.coerce_container_cell_store(&arc, val)?;
                    Value::store_through_cell(&arc, &val);
                } else {
                    // Container identity (§3.1): re-apply the element/key-type
                    // metadata so a typed native array or typed/object hash
                    // written through its shared cell (`my @b := @a; @a = ...`,
                    // a loop-var alias, or a scalar-container-share cell) keeps
                    // its identity. The metadata-tagging block further below is
                    // bypassed by this early return, so it must be applied here.
                    let name = name.clone();
                    let old = arc.load();
                    let decl = self.local_store_decl(code, idx);
                    // The Buf built above for a variable that holds one is no Array.
                    let is_blob = |v: &Value| {
                        matches!(v.view(), ValueView::Instance { class_name, .. }
                            if crate::runtime::utils::is_blob_like_class(class_name.as_str())
                                || crate::runtime::utils::is_buf_like_class(class_name.as_str()))
                    };
                    val = if name.starts_with('%') {
                        self.hash_container_writethrough_value(decl, &name, val, &old)?
                    } else if is_blob(&old.descalarize().deref_container()) && is_blob(&val) {
                        val
                    } else {
                        self.array_container_writethrough_value(decl, &name, val, &old)?
                    };
                    val = self.coerce_container_cell_store(&arc, val)?;
                    // Write back into the EXISTING backing `Gc` (instead of
                    // swapping the cell to a fresh pointer) so any other
                    // holder of the old container (e.g. the outer `%ao` a
                    // loop-var `%a` is aliased to) observes this mutation.
                    crate::vm::vm_var_assign_ops::cell_store_giving_up(&name, &arc, val);
                }
                self.flush_local_to_env(code, idx);
                return Ok(());
            }
        }
        // If the current value is a Proxy, invoke STORE instead of overwriting.
        // Only for an assignment: a `:=` (re)bind or a fresh declaration
        // replaces the slot's binding, so a Proxy left there by an earlier
        // binding of the same name (a caller's `my $r := substr-rw(...)`) must
        // not receive the new value (#9244).
        if !is_bind
            && !is_rebind
            && !scalar_bind
            && !is_vardecl
            && let ValueView::Proxy { storer, .. } = self.locals[idx].view()
            && !storer.is_nil()
        {
            // A variable bound to the Proxy object `.VAR` hands back has no
            // container to assign into (`my $b := $q.VAR; $b = 5`): Rakudo dies
            // with the readonly-variable error and never calls STORE (#16299).
            if self.locals[idx].is_proxy_var_object() {
                return Err(RuntimeError::readonly_variable());
            }
            let proxy_val = self.locals[idx].clone();
            // `SetLocal` pushes nothing: STORE only, no FETCH (#18337).
            loan_env!(self, store_proxy_lvalue(&proxy_val, val))?;
            // A Proxy STORE wrote the referent caller lexical by name; drain the
            // precise retain-on-miss writeback it recorded instead of the blanket
            // env→locals pull.
            self.apply_pending_rw_writeback(code);
            return Ok(());
        }
        // First write through a missing-key `:=` bind: materialize the path into
        // a shared `ContainerRef` cell (phantom-entry; see
        // `materialize_bound_slot_to_cell`).
        // A declaration is a variable of its own: its slot was seeded with the
        // binding of a same-named parameter it shadows.
        if !is_bind
            && !is_rebind
            && !is_vardecl
            && matches!(self.locals[idx].view(), ValueView::HashEntryRef { .. })
        {
            self.materialize_bound_slot_to_cell(code, idx, val)?;
            return Ok(());
        }
        // When binding a Proxy to a variable, update FETCH/STORE closures' captured envs
        // so they can reference the Proxy by its binding variable name (simulating capture-by-ref).
        // A sigilless name keeps the Proxy exactly as it was handed over: a
        // FETCH/STORE method's raw `\SELF:` invocant is the decontainerized
        // Proxy object, whose `.WHAT`/`.^name` must not FETCH again (#21467).
        let val = if name.starts_with('\\') {
            val
        } else {
            crate::vm::vm_var_ops::update_proxy_closure_envs(val, name)
        };
        // Moved, not cloned: a second holder would make every later
        // copy-on-write test on the stored container (`into_list_assignment_container`
        // below) see it as shared and copy it element by element. A bind reads
        // the value back from the slot, which the next block leaves untouched
        // for a bind.
        self.locals[idx] = val;
        // When assigning (not binding) to an untyped hash/array variable, drop
        // container type metadata still attached to the assigned value. The
        // value may share its backing `Arc` with a typed source container
        // (`my @a = @typed`), and an untyped declaration must not present its
        // value as typed. Skip for attribute variables (.h, !h) which get
        // typed metadata from the class definition, not the by-name lane.
        //
        // Also skip for a `constant %h` / `constant @a`: its `declared_type`
        // ("Map" for a `%`-sigil list-coerced constant, per
        // `coerce_constant_hash_value`) is the deliberate final type of the
        // value, not stale element/key metadata inherited from a typed source.
        // Clearing it would demote `constant %h = <a b>` back to a plain Hash.
        if !is_bind && !is_constant {
            let current = std::mem::replace(&mut self.locals[idx], Value::NIL);
            self.locals[idx] = self.untyped_container_assign_value(name, name_sym, current);
        }
        // When binding a typed hash/array to a variable, propagate the container's
        // type constraints to the variable so that subsequent element assignments
        // are type-checked (e.g. `my %h := Hash[Int].new; %h<a> = "b"` should die).
        // QuantHash values (Set/Bag/Mix) are excluded: their element typing is
        // enforced through the container's own metadata and the ctor's key
        // coercion, not an `Associative[ValueType]` variable constraint. Recording
        // a Set's element type as the variable's constraint would wrongly make an
        // untyped `my %qh` typed and block a later rebind (`%qh := Set[Int].new`).
        if is_bind
            && (name.starts_with('%') || name.starts_with('@'))
            && !matches!(
                self.locals[idx].view(),
                ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
            )
        {
            let val = self.locals[idx].clone();
            // An untyped RHS (`@a := [1]`) clears a type left by an earlier
            // bind; the declared constraint survives in the lane either way.
            // Not for a container-trait declaration's internal bind marker
            // (`my %h is BagHash = ...`, see `check_associative_bind_value`):
            // its trait constraint is what `ApplyVarTrait` reads next.
            let constraint = self.types.bound_container_constraint(name, &val);
            if constraint.is_some() || !marks.trait_init() {
                let decl = self.bind_store_decl(code, idx, is_vardecl);
                self.loan_env_for(|i| i.set_var_bound_type_constraint(decl, name, constraint));
            }
        }
        // Circular hash reference fixup: when assigning to a hash variable,
        // if any values in the new hash reference the old hash (captured on the
        // RHS before assignment), replace them with the new hash's Arc to create
        // a true circular reference (matching Raku container semantics).
        if name.starts_with('%') && !is_bind && !is_constant {
            crate::vm::vm_var_assign_ops::fixup_circular_hash_refs(
                &mut self.locals[idx],
                &old_hash_arc,
            );
        }
        // Circular array reference fixup: when assigning to an array variable,
        // if any elements in the new array reference the old array (captured on the
        // RHS before assignment), replace them with the new array's Arc to create
        // a true circular reference (matching Raku container semantics).
        if name.starts_with('@') && !is_bind && !is_constant {
            crate::vm::vm_var_assign_ops::fixup_circular_array_refs(
                &mut self.locals[idx],
                &old_array_arc,
            );
        }
        // Apply the variable's declared element/key type to the stored
        // container. For hashes this embeds the metadata in `HashData` so it
        // travels with the value through later copy-on-write; for arrays it
        // updates the Arc-pointer side table. Done before the value is cloned
        // and propagated to env/aliases below, so every copy carries it.
        if (name.starts_with('@') || name.starts_with('%'))
            && let Some(value_type) = self.slot_type_constraint(code, idx, name, name_sym)
        {
            let info = crate::runtime::ContainerTypeInfo {
                declared_type: if name.starts_with('@')
                    && crate::runtime::native_types::is_native_array_element_type(&value_type)
                {
                    Some(format!("array[{value_type}]"))
                } else {
                    None
                },
                value_type,
                // A bound container keeps the key type it came with.
                key_type: if name.starts_with('%') {
                    let key_type = if is_bind {
                        crate::runtime::hash_key_type_of(&self.locals[idx])
                    } else {
                        old_hash_key_type
                    };
                    key_type.or_else(|| self.slot_hash_key_constraint(code, idx, name, name_sym))
                } else {
                    None
                },
            };
            // Through a capture cell (ADR-0055's container lane): the slot holds
            // only the `ContainerRef`, and tagging that is a no-op — the
            // container inside would never learn its declared element type, so
            // `element_constraint_for` later answered `None` and a
            // `%h is BagHash` re-assignment fell through to the plain-hash
            // initializer.
            let cell = match self.locals[idx].view() {
                ValueView::ContainerRef(cell) => Some(cell.clone()),
                _ => None,
            };
            if let Some(cell) = cell {
                let inner = cell.load();
                let tagged = self.tag_container_metadata(inner, info);
                *cell.lock().unwrap_or_else(|e| e.into_inner()) = tagged;
            } else {
                let stored = std::mem::replace(&mut self.locals[idx], Value::NIL);
                self.locals[idx] = self.tag_container_metadata(stored, info);
            }
        }
        // Container identity (§3, splice.t): copy the final container's contents
        // back into the ORIGINAL backing `Gc` so aliases (a by-value `@a` capture
        // in a list / a `\param`) observe this reassignment. The slot already
        // holds the fully-shaped, metadata-tagged value; we reuse that shape but
        // keep the original pointer. Skip when the pointer is already the same
        // (e.g. a self-referential `@a = @a`), which needs no copy.
        if let Some(old_gc) = &inplace_old_array
            && let ValueView::Array(new_gc, kind) = self.locals[idx].view()
            && !crate::gc::Gc::ptr_eq(old_gc, &new_gc)
        {
            let (new_gc, kind) = (new_gc.clone(), kind);
            self.locals[idx] =
                crate::vm::vm_var_assign_ops::array_inplace_reassign(old_gc, &new_gc, kind);
        } else if let Some(old_gc) = &inplace_old_hash
            && let ValueView::Hash(new_gc) = self.locals[idx].view()
            && !crate::gc::Gc::ptr_eq(old_gc, &new_gc)
        {
            let new = std::mem::replace(&mut self.locals[idx], Value::NIL);
            self.locals[idx] = crate::vm::vm_var_assign_ops::hash_inplace_refill(old_gc, new);
        } else if inplace_old_array.is_none()
            && inplace_old_hash.is_none()
            && !is_bind
            && (name.starts_with('@') || name.starts_with('%'))
        {
            // No reusable same-typed container in the slot (a fresh `my @b = @a`
            // declaration, or a slot that did not hold an array/hash): the `@`/`%`
            // var must own a DISTINCT container per Raku `=` copy semantics, so
            // detach from any shared backing `Gc`. (A reassignment whose slot
            // already holds an array/hash goes through the in-place branches above
            // and keeps its identity.)
            let cur = std::mem::replace(&mut self.locals[idx], Value::NIL);
            // The copy is a list assignment's result: no holes and none of the
            // source's `is default` (#10360).
            self.locals[idx] = if name.starts_with('@') {
                cur.into_list_assignment_container()
            } else {
                crate::vm::vm_var_assign_ops::detach_shared_container(cur)
            };
        }
        // A typed scalar declaration owns a scalar container even when nothing
        // else (closure capture, `:=`, `.VAR`) would have forced boxing.  Its
        // `of` belongs to that cell, so restoring a shadowed outer value also
        // restores its constraint without consulting either name-keyed lane.
        if is_vardecl
            && !is_bind
            && !name.starts_with('@')
            && !name.starts_with('%')
            && !name.starts_with('&')
            && !self.legacy_atomic_lane_owns(name.trim_start_matches('$'))
            && !self.locals[idx].is_container_ref()
            && !matches!(
                self.locals[idx].view(),
                ValueView::Array(..)
                    | ValueView::BufStorage(..)
                    | ValueView::Hash(..)
                    | ValueView::Set(..)
                    | ValueView::Bag(..)
                    | ValueView::Mix(..)
            )
            // Only a binding with a same-named lexical shadow needs a cell to
            // retain its own constraint.  Keeping ordinary typed locals in
            // their existing representation preserves specialized CAS and
            // subset-predicate paths. Asked before the constraint probe: it is
            // one indexed lookup and settles the common (unshadowed) local,
            // where the probe was an env walk per typed declaration (#11467).
            && match name_sym {
                Some(sym) => code.local_slots_of(sym).len(),
                None => code.local_slots_named(name).len(),
            } > 1
            && let Some(constraint) = self.slot_type_constraint(code, idx, name, name_sym)
            // Aggregate/native scalar values have specialized lvalue paths
            // which do not yet accept a scalar cell wrapper. Their own
            // container metadata already carries the relevant constraint.
            && !crate::runtime::native_types::is_native_int_type(&constraint)
            && !matches!(
                constraint.as_str(),
                "atomicint"
                    | "num"
                    | "num32"
                    | "num64"
                    | "str"
                    | "Array"
                    | "Hash"
                    | "List"
                    | "Buf"
                    | "Blob"
                    | "Set"
                    | "SetHash"
                    | "Bag"
                    | "BagHash"
                    | "Mix"
                    | "MixHash"
            )
        {
            let cell =
                crate::gc::Gc::new(crate::value::ContainerCell::new(self.locals[idx].clone()));
            crate::value::register_container_constraint(&cell, &constraint);
            let cell = Value::container_ref(cell);
            crate::value::name_container_cell(&cell, name);
            self.locals[idx] = cell;
        }
        // A `$` variable bound straight to a value has no container, and its
        // readonly kind is a fact about this binding. Seat the value in a
        // binding cell that carries the kind, so a writer in another frame
        // that resolves the name to this binding gets the binding's answer,
        // whatever the readonly registry holds under the name there
        // (ADR-11142 §2.3, #11142).
        if let Some(kind) = readonly_binding_kind {
            self.locals[idx] = Self::readonly_value_binding(self.locals[idx].clone(), kind);
        }
        // Use the potentially fixed-up value for env/shared_vars.
        let val = self.locals[idx].clone();
        // Mark variable as readonly when storing a LazyThunk. Tag-probed first:
        // a `view()` would materialize a lazy Match (see `exec_get_local_op`).
        if val.is_lazy_thunk_value() && matches!(val.view(), ValueView::LazyThunk(..)) {
            self.lexicals.mark_readonly(name);
        }
        // `(B)` per-store env-write: a slot-authoritative plain lexical skips its
        // env mirror — the slot is the single source of truth, so env-COW drops
        // the write (docs/archive/lexical-scope-slot-campaign.md). Excludes binds/constants
        // (env-shape carriers), captured/reflective frames (read the caller's env
        // by name), and names still in `needs_env_sync` (a mechanism consumer). The
        // term-symbol block and `:=` alias chain below stay unconditional.
        //
        // Also excludes a bare-type-object REBIND (`$s := IB`, #9730):
        // `type_object_assign_error` reads the bound value back through
        // `self.env().get(name)` (the cold error path has only the NAME, not
        // this slot's index), so a slot this optimization judged
        // "authoritative" would leave that read seeing the stale pre-bind
        // value — a `my $s;` declaration's `Any` — instead of the type this
        // bind just installed.
        // A scalar `:=` of a container (`my $v := %h.AT-KEY($k)`, `my $v :=
        // callsame`) binds the name to that cell: the env mirror must name it
        // too, because an `is rw` callee binds the caller's container by name
        // (`bind_function_args_values`' shared-cell lookup) and would mint a
        // detached cell from a stale entry (#13207).
        let skip_env_write = !is_bind
            && !(scalar_bind && val.is_container_ref())
            && !is_constant
            && !bind_marks_type_object
            && !code.needs_env_sync.get(idx).copied().unwrap_or(true)
            && !code.mirrors_all_params()
            && Self::term_symbol_from_name(name).is_none();
        // A rebind (`$a := EXPR`) replaces the name's binding, so the env entry
        // must stop naming the container it was bound to before. When that
        // entry is a shared `ContainerRef` cell (left by an earlier
        // `my $f := $a`, which put `$a` and `$f` in one cell), every by-name
        // env write would otherwise store the NEW value *through* that old
        // cell, re-binding `$f` along with `$a` (#9207). Replace the entry
        // outright instead of writing through it. A whole-container rebind
        // (`%b := {...}`, which also carries the bind mark) is the same case:
        // after `my %b := %a` the entry is the cell `%a` shares (#9357).
        let rebind_detaches_env_cell = is_rebind
            && (!is_bind
                // `my $*p := $h; $*p := $*p<k>`: a `my`-declared dynamic is this
                // frame's own binding, so a rebind to a deferred element detaches
                // it from the cell it shares with `$h` like a plain lexical
                // (writing through would clobber `$h`). An undeclared `$*x := ...`
                // in a callee rebinds the caller's dynamic, so it keeps writing
                // through.
                //
                // The same holds for a rebind to any non-container value
                // (`my $*OUT = $*ERR; $*OUT := $handle`): writing through would
                // leave the `$*OUT` twin key naming the old handle, so `say`
                // kept printing to it (#16173).
                || code
                    .locals_sym
                    .get(idx)
                    .is_some_and(|sym| code.dynamic_declared_sym.contains(sym))
                || name.starts_with(['@', '%', '&']))
            && !val.is_container_ref()
            && matches!(
                self.env().get(name).map(Value::view),
                Some(ValueView::ContainerRef(_))
            );
        if rebind_detaches_env_cell {
            self.env_mut().insert(name.to_string(), val.clone());
            // A dynamic (`my $*OUT`) has a twin key (`$*OUT` / `*OUT`) that
            // `say` / `put` / `print` read by name: the detached binding
            // must reach it too, or the output keeps going to the old handle
            // (#16173).
            if let Some(twin) = crate::runtime::utils::twigil_dynamic_alias(name) {
                self.env_mut().insert(twin, val.clone());
            }
        } else if (is_bind || is_constant) && name.starts_with('@') {
            // For `:=` bind and `constant @x`, bypass set_shared_var's
            // List->Array normalization so the container type is preserved.
            self.env_mut().insert(name.to_string(), val.clone());
        } else if code.is_plain_local(idx) {
            // Plain lexical (no sigil/twigil/qualifier — the overwhelmingly
            // common SetLocal): every alias branch of the full mirror is
            // unreachable, so take the one-Symbol-insert writer and skip the
            // per-store `Symbol::intern` + `Main::` probe (J4d; profiled at
            // ~12% of a hot Num loop). Same writer flush_local_to_env uses.
            if !skip_env_write {
                let sym = code.locals_sym.get(idx).copied();
                self.set_env_plain_lexical(name, sym, val.clone());
            }
        } else if (is_vardecl
            && !is_bind
            && !is_rebind
            && !is_constant
            && (code.is_routine || code.declared_in_routine)
            || (is_vardecl || is_bind)
                && Self::declares_variable_of(code, idx)
                && self.in_eval_unit_code())
            && crate::env_key_names::is_plain_code_lexical_name(name)
        {
            // A routine's own `my &c = ...` declaration: a fresh binding of a
            // plain code lexical, which no alias branch of the full mirror can
            // apply to (no package qualifier, no twigil, no operator category,
            // and the routine's own binding is never the compunit's, #19887).
            // The one-Symbol insert a plain scalar declaration takes, instead
            // of the by-name writer's intern and alias probes (~3k Ir per
            // declaration in a closure-bearing light frame, #20479).
            // An `EVAL` runs in the frame of its caller, whose cell of the
            // name must not take the value (#26191).
            let sym = code.locals_sym.get(idx).copied();
            self.set_env_plain_lexical(name, sym, val.clone());
        } else if skip_env_write && code.is_plain_container_local(idx) {
            // A plain `@`/`%` lexical is slot-authoritative on the same terms
            // as a plain scalar (ADR-0039 §4.2's third bullet): its readers
            // reach it by slot or upvalue, so the env mirror is skipped.
        } else if (!is_bind || name.starts_with(['%', '&']))
            && (code.is_routine
                || code.declared_in_routine
                || code.lexically_in_routine
                || code.hiding_block_slots.contains(&(idx as u32))
                || self.in_eval_unit_code())
            && (is_vardecl || Self::declares_variable_of(code, idx))
        {
            // A variable the running routine declares itself is its own
            // binding: never the compunit's same-named variable (#19887). Nor
            // is one that hides it (`where { do { my @e = 3 }; ... }`), or one
            // that an `EVAL` declares (#26191).
            self.set_env_routine_own_for(name, code.locals_sym.get(idx).copied(), val.clone());
        } else {
            self.set_env_with_main_alias_sym(name, code.locals_sym.get(idx).copied(), val.clone());
        }
        if let Some(symbol) = Self::term_symbol_from_name(name) {
            // A sigilless `my \term:<x>` (stored `\term:<x>`) makes `x` a term,
            // so its mirror is the term key `\x` (ADR-12441).
            let mirror = if crate::runtime::term_names::term_spelling(name).is_some() {
                crate::runtime::term_names::term_key(symbol)
            } else {
                symbol.to_string()
            };
            self.env_mut().insert(mirror, val.clone());
            if !self.current_package_is_global() {
                let pkg = self.current_package_str();
                self.env_mut()
                    .insert(format!("{pkg}::term:<{symbol}>"), val.clone());
            }
        }
        // Follow the `:=` alias chain from this variable, if it has one. No
        // `__mutsu_sigilless_*` key can exist unless the program created a
        // sigilless/`:=` binding, so the whole walk (and its `format!`) is skipped
        // otherwise.
        let mut alias_name = if crate::env::closure_meta_keys_possible() {
            code.alias_sym(idx)
                .and_then(|sym| self.env().get_sym(sym))
                .and_then(|v| {
                    if let ValueView::Str(name) = v.view() {
                        Some(name.to_string())
                    } else {
                        None
                    }
                })
        } else {
            None
        };
        let mut seen_aliases = std::collections::HashSet::new();
        // Slots the forward walk writes. A `:=` records each alias's target as the
        // *root* of the chain (`my $y := $x; my $z := $y` stores `alias::z == "x"`),
        // so the walk from `z` reaches `x` but never the sibling alias `y`. Feeding
        // these slots into the reverse propagation below closes the bind group.
        let mut aliased_slots: Vec<usize> = Vec::new();
        while let Some(current_alias) = alias_name {
            if !seen_aliases.insert(current_alias.clone()) {
                break;
            }
            if let Some(slot) = self.find_local_slot(code, &current_alias) {
                aliased_slots.push(slot);
            }
            self.check_sigilless_alias_target_constraint(&current_alias, &val)?;
            // An `Array` / `Hash` the alias target already holds is the node
            // `SigillessAggregateStore` just stored into in place (ADR-19693
            // D1): the target sees the write, so neither the by-name copy nor
            // the caller's slot drain has anything to do for this hop.
            let target_holds_node = Self::sigilless_store_goes_into(&val)
                && self
                    .env()
                    .get(&current_alias)
                    .is_some_and(|v| v.deref_container().same_binding(&val));
            if !target_holds_node {
                self.update_local_if_exists(code, &current_alias, &val);
                self.env_mut().insert(current_alias.clone(), val.clone());
                // Sigilless attribute write: mirror an attr-twigil alias (`!x`)
                // into self's shared cell (no-op for non-attribute aliases).
                // Stage 2c (ii).
                self.write_self_attr_cell(&current_alias, val.clone());
                // Slice F: a sigilless param (`\target`) aliases a caller
                // variable; record it so the call-site drain writes the env
                // value through to the caller's local slot (without relying on
                // the reverse pull).
                self.coherence
                    .pending_rw_writeback_sources
                    .push(current_alias.clone());
            }
            let next_key = runtime::sigilless_alias_key(&current_alias);
            alias_name = self.env().get_sym(next_key).and_then(|v| {
                if let ValueView::Str(name) = v.view() {
                    Some(name.to_string())
                } else {
                    None
                }
            });
        }
        // Reverse propagation: when writing to a variable that is the source
        // of another variable's `:=` binding, update the bound variable's
        // local slot too.  For example, `my $y := $x; my $x = 3;` must
        // update $y's slot so it reads 3.
        // Uses local_bind_pairs recorded at binding time to avoid
        // cross-scope name collisions.
        //
        // The pairs point root -> alias, so writing the root reaches every alias
        // directly. Writing an *alias* only reaches the root (through the forward
        // chain walk above); the root's other aliases are its siblings, not its
        // targets, and would keep a stale value (`my $y := $x; my $z := $y; $z = 9`
        // left `$y` at its old value). Propagating from the slots the walk wrote —
        // i.e. from the root as well as from `idx` — closes the group, so every name
        // bound together observes the write regardless of which one is assigned.
        // The pairs are per-frame (saved/restored across calls), but a frame torn
        // down by an exception can leave a pair whose slot index does not address
        // this frame's `locals`. Skip those rather than index out of bounds.
        for &(source, target) in &self.local_bind_pairs {
            if target < self.locals.len() && (source == idx || aliased_slots.contains(&source)) {
                self.locals[target] = val.clone();
            }
        }
        if let Some(attr) = name.strip_prefix('.') {
            self.env_mut().insert(format!("!{}", attr), val.clone());
        } else if let Some(attr) = name.strip_prefix('!') {
            self.env_mut().insert(format!(".{}", attr), val.clone());
        }
        if name == "_"
            && !is_rebind
            && !crate::vm::vm_core_helpers::is_topic_ro_assignment(&val)
            && let Some(ref source_var) = self.topic_state.topic_source_var
            && !source_var.starts_with('@')
            && !source_var.starts_with('%')
        {
            let sv = source_var.clone();
            self.set_env_with_main_alias(&sv, val.clone());
            self.update_local_if_exists(code, &sv, &val);
            // An attribute topic (`with $!result { .PQclear; $_ = Nil }` —
            // DBDish::Pg's StatementHandle.finish) must reach self's attribute
            // cell, not just the env mirror: the stale cell otherwise keeps the
            // freed C pointer and the next finish double-frees it.
            if Self::attr_twigil_base(&sv).is_some() && !Self::is_non_mirrorable_attr_value(&val) {
                self.write_self_attr_cell(&sv, val.clone());
            }
        }
        if name == "_" && is_rebind && self.topic_state.given_topic_depth > 0 {
            // `$_ := value` replaces the topic's binding. Later writes in
            // this given/with body must no longer target the old source.
            if val.is_container_ref() {
                self.lexicals.unmark_readonly(name);
            } else {
                let kind = topic_rebind_source_kind.unwrap_or(crate::ast::ReadonlyKind::Immutable);
                self.lexicals.mark_readonly_with(name, kind);
            }
            self.topic_state.given_topic_rebound = true;
            self.topic_state.topic_source_var = None;
            self.topic_state.topic_container_source = None;
        }
        // ADR-0022 Slice 5: a companion env marker recording that `name` is a
        // `constant` — the runtime-visible twin of the compiler's
        // `constant_vars_in_scope`, needed because `interpolate_regex_scalars`
        // (regex `$name` interpolation) runs long after compilation, on a bare
        // `&self` with no compiler access. Mirrors the established
        // `__mutsu_sigilless_readonly::` companion-key convention (same env
        // map, same overlay/tombstone scoping — a `my $x` that later shadows
        // an outer `constant $x` correctly un-marks it here, exactly as that
        // marker is cleared on shadowing). Only ever consulted by
        // `Interpreter::is_compile_time_constant_scalar`; scalar names only
        // (an `@`/`%`-sigiled `constant` never participates in `$name` regex
        // interpolation).
        if !name.starts_with('@') && !name.starts_with('%') && !name.starts_with('&') {
            if is_constant {
                self.lexicals
                    .constant_var_names_seen
                    .insert(Symbol::intern(name));
                self.note_constant_marker(name);
            } else if is_vardecl && !is_bind && self.lexicals.constant_name_seen(name, None) {
                self.clear_constant_marker(name);
            }
        }
        Ok(())
    }

    /// A cell an earlier scope (an `is rw` binding, a shared lexical) left in
    /// env under the name of the declaration in `slot` must not outlive the
    /// fresh binding: the slot no longer holds it (ADR-0097 §15 env/slot
    /// invariant). Same replacement the generic declaration store makes. A
    /// name no env ever held as a key (`maybe_env_key`) has no such cell, and
    /// the bit answers without the chain walk.
    // Cost: O(1); O(d) for a name that was an env key, d = the chain's depth.
    pub(super) fn drop_outlived_env_cell(&mut self, code: &CompiledCode, slot: usize) {
        if let Some(sym) = code.locals_sym.get(slot).copied() {
            self.drop_env_cell_of(sym, &code.locals[slot]);
        }
    }

    /// [`Self::drop_outlived_env_cell`] of the variable `name`.
    // Cost: as `drop_outlived_env_cell`.
    fn drop_env_cell_of(&mut self, sym: Symbol, name: &str) {
        if self.env_holds_container(sym) {
            if self.lexicals.our_scalar_cell_names.contains(name) {
                self.env_mut().remove_sym(sym);
            } else {
                self.env_mut().insert_sym(sym, Value::NIL);
            }
        }
    }

    /// Whether the env entry of `sym` is a container.
    // Cost: as `drop_outlived_env_cell`.
    fn env_holds_container(&self, sym: Symbol) -> bool {
        crate::symbol::maybe_env_key(sym)
            && matches!(
                self.env().get_sym(sym).map(Value::view),
                Some(
                    ValueView::ContainerRef(_)
                        | ValueView::Proxy { .. }
                        | ValueView::HashEntryRef { .. }
                )
            )
    }

    // Cost: O(1) amortized: the slot lookups and the `state`-name test are hash probes
    // into the chunk's name index (built once per chunk, O(L)), so a sub with K `my`
    // declarations pays O(K) per call; plus O(b), b = live `:=` pairs of the frame.
    pub(super) fn exec_set_var_dynamic_op(&mut self, code: &CompiledCode, op: &OpCode) {
        // An anonymous `state $` nothing can reach by name has nothing for
        // this op to prepare (#7573).
        if code.set_var_dynamic_is_inert(op) {
            return;
        }
        // (A staging array's store runs the declaration if it has to.)
        if let OpCode::SetVarDynamic {
            local_slot: Some(slot),
            ..
        } = op
            && self.is_staging_slot(code, *slot as usize)
        {
            return;
        }
        self.declare_variable(code, op);
    }

    /// What [`Self::exec_set_var_dynamic_op`] does for a declaration that has
    /// something to prepare.
    // Cost: as `exec_set_var_dynamic_op`.
    pub(super) fn declare_variable(&mut self, code: &CompiledCode, op: &OpCode) {
        let OpCode::SetVarDynamic {
            name_idx,
            dynamic,
            local_slot,
            reset,
            type_follows,
            bind_declaration,
            shadows_by_name,
        } = op
        else {
            unreachable!("SetVarDynamic handler received another opcode")
        };
        let (name_idx, dynamic, local_slot, reset, type_follows, bind_declaration) = (
            *name_idx,
            *dynamic,
            *local_slot,
            *reset,
            *type_follows,
            *bind_declaration,
        );
        let shadows_by_name = *shadows_by_name;
        // The bindings recorded for this slot are those of a same-named
        // variable of an earlier block, or of an earlier iteration.
        if !self.local_bind_pairs.is_empty()
            && reset != crate::opcode::DeclReset::Keep
            && let Some(slot) = local_slot
        {
            let slot = slot as usize;
            self.local_bind_pairs
                .retain(|&(source, target)| source != slot && target != slot);
        }
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        // The env is Symbol-keyed and this op runs on *every* `my` declaration
        // (five times per iteration of a loop body that declares five lexicals),
        // so the name is interned once per constant slot instead of on each
        // execution.
        let name_sym = code.const_sym(name_idx);
        loan_env!(self, set_var_dynamic(name, dynamic));
        // A declaration is a fresh binding: a readonly mark left by an outer
        // same-named one (`my @names is List` in a module, class or role body
        // -- the set is keyed by bare name) does not apply to it. The
        // declaration's own traits re-mark it right after this op. Journaled
        // like any unmark, so leaving the frame restores the outer mark.
        // The scope the declaration is in puts the outer mark back.
        let marked = !self.lexicals.readonly_vars.borrow().is_empty();
        // A name without a mark has nothing to put back; what marks it later
        // records that itself (#23884).
        if bind_declaration || (marked && self.lexicals.readonly_kind_sym(name_sym).is_some()) {
            self.note_prior_mark(name_sym);
        }
        if marked {
            self.lexicals.unmark_readonly_sym(name_sym);
        }
        // A scalar declaration whose slot is its variable's only home keeps
        // nothing in env and no per-scope bookkeeping: see
        // `env_free_decl_slot`.
        // One that hides a variable whose cell the env holds goes the long way,
        // which notes the cell for the scope to put back.
        let env_free_slot =
            self.env_free_decl_slot(code, name, dynamic, bind_declaration, local_slot);
        // So does one whose hidden variable a `:=` left there under the name.
        let hides_cell = env_free_slot
            .is_some_and(|slot| shadows_by_name || code.shadowed_slot(slot as u32).is_some())
            && self.env_holds_container(name_sym);
        if !hides_cell && let Some(slot) = env_free_slot {
            self.drop_outlived_env_cell(code, slot);
            // An untyped declaration still drops a stale same-named constraint.
            if !type_follows {
                self.vm_set_var_type_constraint_for(name, Some(name_sym), None);
            }
            if reset != crate::opcode::DeclReset::Keep {
                self.locals[slot] = if type_follows {
                    // The `SetVarType` that follows seeds the declared type.
                    Value::NIL
                } else {
                    Value::package(crate::symbol::wk::any())
                };
            }
            return;
        }
        // A `my $*name` is this frame's own binding of the dynamic, not the
        // process-level one `PROCESS::<$name>` reports (`process_stash_entries`).
        // So is a `my &*name`: without the mark its first store published the
        // callable as the process binding, which outlived the frame (#13705).
        if dynamic
            && (name.starts_with('*')
                || name.starts_with("@*")
                || name.starts_with("%*")
                || name.starts_with("&*"))
        {
            self.env_mut()
                .insert_sym(MetaNs::LexicalDynamic.key(name_sym), Value::TRUE);
        }
        // A fresh declaration without an explicit type must not inherit stale
        // constraints from an earlier lexical with the same name. The slot's
        // pre-interned symbol spares the clear a re-hash of the name (#7736).
        // A typed declaration's own registration is the next op and overwrites
        // the entry anyway (see `OpCode::SetVarDynamic::type_follows`).
        // The record this declaration replaces, kept for the loop-exit
        // restore of a shadowed variable below (#21717). No typed `name`
        // anywhere means there is none to keep.
        let shadowed_record =
            crate::runtime::runtime_var_meta::env_type_constraint_seen_for(name_sym).then(|| {
                let key = crate::runtime::runtime_var_meta::type_meta_key_for_sym(name_sym);
                (key, self.env().get_sym(key).cloned())
            });
        if reset != crate::opcode::DeclReset::Keep && !code.is_state_name(name) {
            self.forget_alias_record_at_declaration(name_sym);
        }
        if !type_follows {
            self.vm_set_var_type_constraint_for(name, Some(name_sym), None);
        }
        if !name.starts_with('@') && !name.starts_with('%') && !name.starts_with('&') {
            loan_env!(self, reset_atomic_var_key_decl(name));
        }
        // A fresh @-variable declaration must clear any CAS atomic array
        // state left over from a previous lexical with the same name
        // (e.g. when `my @arr[N]` is declared inside a loop body).
        if name.starts_with('@') {
            self.threads.clear_atomic_array_state(name);
        } else if name.starts_with('%') {
            self.threads.clear_atomic_hash_state(name);
        }
        // Before this loop-body-local declaration overwrites the env entry for
        // `name`, record the outer value it shadows so the enclosing same-named
        // binding can be restored when the loop exits. A `my` in a
        // `while`/`until`/`loop` condition (`loop_cond_active`) is
        // enclosing-scoped and often read after the loop: the scope around the
        // loop records it, if there is one. Only record names that
        // already had a binding (a genuine shadow — there is nothing to clobber
        // otherwise), and only the first time in this loop scope so the saved
        // value is the pre-loop one. See Interpreter::loop_local_saved_env.
        //
        // Crucially, only record names the compiler scoped to the loop body — i.e.
        // names with a local slot in `code.locals`. A `my` in a *statement
        // modifier* loop (`(my @a).push: $_ for ^3`) introduces no block, so the
        // compiler scopes it to the *enclosing* unit as an env-only var with no
        // local slot; it is enclosing-scoped (read after the loop) and must NOT be
        // restored. Restoring it would wipe an accumulated `0,1,2` back to its
        // first-iteration value. Genuine body-local shadows (`for {...{ my @a }}`)
        // always get a slot, so this distinguishes the two reliably.
        //
        // `already_loop_local` is tested FIRST (it is a plain set probe): from the
        // second iteration on it is true for every body-local `my`, which makes
        // `has_coherent_slot` false regardless — so the env read and the O(locals)
        // coherence scan below are pure waste on all but the first iteration.
        let in_condition = self.topic_state.loop_cond_active;
        let declared = &self.topic_state.loop_local_vars;
        let already_loop_local = declared.last().is_some_and(|s| s.contains(&name_sym))
            || in_condition
                && declared
                    .declaring(true)
                    .is_some_and(|s| s.contains(&name_sym));
        let prev_env_value = if already_loop_local {
            None
        } else {
            // A hoisted sub of this scope may have put this variable's own
            // cell there already (`vm_hoist_capture_cells.rs`).
            let current = if shadows_by_name {
                // A caller's variable of the name is not what this one hides,
                // and must not be put into this frame at the block's end.
                self.env().get_sym_in_frame(name_sym)
            } else {
                self.env().get_sym(name_sym)
            };
            match self.shadowed_by_hoist_cell(current) {
                Some(before) => before,
                None => current.cloned(),
            }
        };
        if !already_loop_local && prev_env_value.is_none() {
            // The name did not exist before this body-local declaration, so there
            // is nothing to *restore* — but the entry this `my` is about to create
            // must not outlive the block either. Record a removal marker.
            //
            // Gated on the declaration having a local slot, the same discriminator
            // the shadow branch below relies on: a `my` in a *statement modifier*
            // loop (`(my @a).push: $_ for ^3`) introduces no block and is scoped to
            // the ENCLOSING unit with no slot, so it must survive the loop.
            //
            // A `state` declaration is excluded outright: it is re-executed every
            // iteration but denotes ONE binding that must persist across them (and
            // past the loop, for the next call). Removing it at loop exit emptied
            // zef's `for @*ARGS -> $arg { state @named; ... LAST { ... } }` arg
            // reordering, which broke every `zef` invocation.
            // `local_slots_of` answers "does `name` own a slot" from the chunk's
            // name index instead of scanning every local (#9170).
            // One that hides an outer variable of the name always goes: the
            // name means that one again, and env is no home of its value.
            let is_body_local = shadows_by_name
                || !code.local_slots_of(name_sym).is_empty() && !code.is_state_name(name);
            if is_body_local
                && let Some(saved) = self
                    .topic_state
                    .loop_local_saved_env
                    .declaring_mut(in_condition)
                && !saved.contains_key(&name_sym)
            {
                saved.insert(name_sym, None);
                if shadows_by_name
                    && let Some(declared) =
                        self.topic_state.loop_local_vars.declaring_mut(in_condition)
                {
                    declared.uncovers.push(name_sym);
                }
            }
        }
        if !already_loop_local && let Some(prev) = prev_env_value {
            // Only record a *genuine, live* enclosing binding for restoration.
            // The restore writes back both env and the local slot, so the value
            // being shadowed must be a real outer binding that is backed by a
            // local slot whose value is coherent with env. A leaked or freshly
            // hoisted env entry is NOT: e.g. a statement-modifier `(my @a)` whose
            // name collides in the frame-wide `code.locals` with a *popped* sibling
            // block's slot (`{ my @a=... } { (my @a).push: $_ for ^3 }`) leaves
            // env=[] but that slot reset to Nil — env and slot disagree. Recording
            // it would wipe the accumulated `0,1,2` back to the hoisted empty value
            // at loop exit. Requiring slot==env restores only true shadows
            // (`my @a=1,2,3; for { my @a=7,8 }` keeps the outer `1,2,3`) and leaves
            // enclosing-scoped statement-modifier declarations alone.
            // Names this loop already declared in a prior iteration
            // (`loop_local_vars`, populated below) are excluded by the
            // `already_loop_local` guard on the `if` above: after iteration 1 of an
            // accumulating statement-modifier loop, env and slot agree on the
            // partial result, which would spuriously look coherent; that value is
            // the loop's own, not an enclosing binding.
            // Do not use Value's structural equality here. An instance can
            // contain a reference cycle, and comparing such a value against
            // the env snapshot would recurse through its attributes forever.
            // The coherence test only needs an O(1), conservative proof that
            // the slot still holds the same value; the shared identity helper
            // handles heap values by identity and scalars by value.
            let has_coherent_slot = code.local_slots_of(name_sym).iter().any(|&i| {
                self.locals.get(i as usize).is_some_and(|slot| {
                    crate::vm::vm_method_dispatch::cheaply_unchanged(slot, &prev)
                })
            });
            // A closure keeps an array in the cell of its slot, which env need
            // not have. A declaration that stores by name (a constant) takes
            // that cell back at its scope's end, not env's copy (#25706).
            let hidden_cell =
                if local_slot.is_none() && name.starts_with(['@', '%']) && !prev.is_container_ref()
                {
                    let slots = code.local_slots_of(name_sym).iter().rev();
                    slots
                        .filter_map(|&slot| Some((slot, self.locals.get(slot as usize)?)))
                        .find(|(_, held)| held.is_container_ref())
                        .map(|(slot, held)| (slot, held.clone()))
                } else {
                    None
                };
            // A variable that a `:=` rebinds, or that an `our sub` reads after
            // the block, puts its container in env under its name. The entry
            // there may be of a variable of the enclosing routine or class
            // body, which has no slot in this chunk.
            let hides_outer_routines = local_slot.is_some_and(|slot| {
                code.shadowed_slot(slot).is_none()
                    && (code.rebound_slots.contains(&slot)
                        || code.needs_cell_escaping_our_sub.contains(&name_sym))
            });
            if has_coherent_slot || shadows_by_name || hidden_cell.is_some() || hides_outer_routines
            {
                // The shadowed variable's type record goes back with it: this
                // declaration rewrites (`my Int $x`) or removes (an untyped
                // `my $x`) `__mutsu_type::x` for the body only (#21717).
                let record = shadowed_record;
                if let Some(saved) = self
                    .topic_state
                    .loop_local_saved_env
                    .declaring_mut(in_condition)
                    && !saved.contains_key(&name_sym)
                {
                    let (hidden_slot, prev) = match hidden_cell {
                        Some((slot, cell)) => (Some(slot), cell),
                        None if hides_outer_routines => {
                            (Some(crate::runtime::topic_state::LoopLocals::NO_SLOT), prev)
                        }
                        None => (local_slot.and_then(|slot| code.shadowed_slot(slot)), prev),
                    };
                    saved.insert(name_sym, Some(prev));
                    let handler_writes = self.control.inline_slot_write_gen;
                    if let Some(declared) =
                        self.topic_state.loop_local_vars.declaring_mut(in_condition)
                    {
                        declared.hides_since.get_or_insert(handler_writes);
                        if let Some(shadowed) = hidden_slot {
                            declared.shadowed_slots.push((name_sym, shadowed));
                        }
                    }
                    if let Some((key, value)) = record {
                        saved.entry(key).or_insert(value);
                    }
                }
            }
        }
        // The declaration's own store must not reach the hidden variable.
        if let Some(slot) = env_free_slot.or(local_slot.map(|slot| slot as usize))
            && (hides_cell || shadows_by_name && !already_loop_local)
        {
            self.drop_outlived_env_cell(code, slot);
        } else if local_slot.is_none() && shadows_by_name && !already_loop_local {
            // A `constant` stores by name.
            self.drop_env_cell_of(name_sym, name);
        }
        // Pre-initialize the variable in the env with a default value so that
        // closures created during the RHS expression can capture it.
        // This enables capture-by-reference patterns like:
        //   my $proxy := Proxy.new(STORE => -> $, \v { $proxy.VAR... })
        //
        // Skip &-sigiled variables here: seeding the lexical environment with
        // `&name = Any` before the RHS runs makes `EVAL(q[sub name() { ... }])`
        // look like a routine redeclaration instead of producing a callable to
        // bind into `my &name = ...`.
        if reset != crate::opcode::DeclReset::Keep
            && let Some(slot) = local_slot
        {
            self.seed_unset_slot(code, slot as usize, name, name_sym, type_follows);
        }
        if reset != crate::opcode::DeclReset::Keep && !name.starts_with('&') {
            // The first execution of a body-local declaration leaves an outer
            // same-named binding in place while the initializer runs, unless
            // the initializer reads the new binding (`DeclReset::Shadow`,
            // #9770). Once this declaration has run in a loop body, however,
            // its binding is reused by the next iteration and must be reset
            // before a failing initializer can leave the prior iteration's
            // value in place -- unless the compiler proved nothing can observe
            // that (`DeclReset::SeedIfUnbound`), which spares a hot loop body an
            // env write per declaration per iteration (#9537).
            // A typed scalar also resets on its first execution when it
            // shadows an outer binding: SetVarType must see this declaration's
            // Nil seed, not the outer value, before the initializer runs.
            let seed_declared_type = type_follows && !bind_declaration;
            // `had_binding` is only asked when the cheaper terms did not already
            // decide to reset: a typed scalar (the hot loop-body `my int $x`)
            // resets unconditionally, so it skips the env probe (#12151).
            let reset_decided = reset == crate::opcode::DeclReset::Shadow
                || reset == crate::opcode::DeclReset::Fresh && seed_declared_type;
            let had_binding = !reset_decided && self.env().contains_key_sym(name_sym);
            let reset_existing = reset_decided
                || reset == crate::opcode::DeclReset::Fresh
                    && had_binding
                    && self
                        .topic_state
                        .loop_local_vars
                        .last()
                        .is_some_and(|set| set.contains(&name_sym));
            let default = if seed_declared_type && !name.starts_with(['@', '%']) {
                // The following SetVarType seeds the declared type object (or
                // a native default). Resetting to Any would leave that seed
                // blocked when an initializer throws in a later iteration.
                Value::NIL
            } else if name.starts_with('@') {
                Value::real_array(Vec::new())
            } else if name.starts_with('%') {
                Value::hash(ValueMap::default())
            } else {
                Value::package(crate::symbol::wk::any())
            };
            // A slot holding the cell a hoisted sub seeded for this very
            // declaration (#9911) keeps the cell: the fresh binding is the
            // cell's, so the sub still shares it.
            let kept_hoist_cell = (reset_existing || !had_binding)
                && !self.lexicals.hoist_pending_cells.is_empty()
                && local_slot.is_some_and(|slot| {
                    self.reset_hoist_pending_cell(code, slot as usize, name, &default)
                });
            if !kept_hoist_cell
                && (reset_existing || !had_binding)
                && let Some(slot) = local_slot
                && let Some(local) = self.locals.get_mut(slot as usize)
            {
                // A declaration creates a fresh binding before its
                // initializer runs. If the initializer throws, there is no
                // SetLocal store to replace the old value, so reset the slot
                // here instead of leaking a previous loop iteration's value.
                *local = default.clone();
            }
            if !kept_hoist_cell && (reset_existing || !had_binding) {
                crate::env::note_env_key(name);
                self.env_mut().insert_sym(name_sym, default);
            }
        }
        if dynamic {
            self.note_gather_body_dynamic(code, name_sym);
        }
        // Track this variable as declared within the current block scope.
        // BlockScope restoration uses this to avoid propagating block-local
        // variable values back to the outer scope.
        let own_of_block = match self.lexicals.block_declared_vars.last_mut() {
            Some(set) => set.insert(name_sym),
            None => false,
        };
        if shadows_by_name {
            self.note_value_block_hides(code, name_sym, own_of_block);
        }
        // Track loop-body declarations so a closure created in the body can mark
        // this name as a per-iteration `owned_capture` (see Interpreter::loop_local_vars).
        if let Some(set) = self.topic_state.loop_local_vars.last_mut() {
            set.insert(name_sym);
        }
        if in_condition && let Some(set) = self.topic_state.loop_local_vars.declaring_mut(true) {
            set.insert(name_sym);
        }
        if let Some(set) = self.topic_state.loop_local_vars.declaring_mut(in_condition) {
            // A trait of the declaration may still mark the name.
            set.note_prior_mark(name_sym, None);
        }
    }

    /// Give the unset `slot` of the variable `name`, which its declaration is
    /// about to fill, the variable's default. A `LEAVE` phaser of a routine
    /// whose initializer threw reads the slot, and an unset one sends it to the
    /// name, which a caller's activation of the same routine has (#26116). An
    /// entry of the running frame itself is the one to read, and a code slot
    /// also answers for a routine of its name that the initializer declares.
    // Cost: O(1), plus one by-name lookup; O(s) for a code variable, s = the
    // routines this code declares.
    fn seed_unset_slot(
        &mut self,
        code: &CompiledCode,
        slot: usize,
        name: &str,
        name_sym: Symbol,
        type_follows: bool,
    ) {
        let callers = self.env().get_sym(name_sym);
        // The declaration itself seeds the entry of a name that is nowhere.
        if callers.is_none()
            || name.strip_prefix('&').is_some_and(|routine| {
                code.sub_decl_plans
                    .iter()
                    .any(|plan| plan.name.as_str() == routine)
            })
        {
            return;
        }
        // A method's entry can also have filled the slot from that entry.
        if type_follows
            || !self.locals.get(slot).is_some_and(|held| {
                held.is_nil()
                    || callers.is_some_and(|callers| {
                        crate::vm::vm_method_dispatch::cheaply_unchanged(held, callers)
                    })
            })
            || self.env().get_sym_in_frame(name_sym).is_some()
        {
            return;
        }
        self.locals[slot] = match name.as_bytes().first() {
            Some(b'@') => Value::real_array(Vec::new()),
            Some(b'%') => Value::hash(ValueMap::default()),
            Some(b'&') => Value::package(crate::symbol::Symbol::intern("Callable")),
            _ => Value::package(crate::symbol::wk::any()),
        };
    }

    /// Record the readonly mark `name_sym` carries now, before a declaration of
    /// the innermost loop body or branch touches it. A declaration in a loop's
    /// condition is of the scope around the loop.
    // Cost: O(m), m = names recorded in that scope.
    #[inline]
    pub(super) fn note_prior_mark(&mut self, name_sym: Symbol) {
        let in_condition = self.topic_state.loop_cond_active;
        if let Some(scope) = self.topic_state.loop_local_vars.declaring_mut(in_condition) {
            scope.note_prior_mark(name_sym, self.lexicals.readonly_kind_sym(name_sym));
        }
    }

    pub(super) fn exec_assign_expr_local_op(
        &mut self,
        code: &CompiledCode,
        idx: u32,
    ) -> Result<(), RuntimeError> {
        let r = self.exec_assign_expr_local_op_inner(code, idx);
        // Phase 3 Stage 2: write-through scalar attribute writes to the cell.
        if r.is_ok() {
            self.mirror_attr_local_to_cell(code, idx as usize);
        }
        r
    }
}

/// Whether a type constraint could ever have been registered for this
/// slot's name — the one term of the list below that
/// [`crate::runtime::Interpreter::exec_set_local_scalar_fast`] answers for itself, because it can
/// look at the incoming value and prove the typed branch is the identity
/// for it (see [`crate::runtime::Interpreter::native_typed_store_is_identity`]). Every other
/// caller wants the term included, which is what
/// [`crate::runtime::Interpreter::set_local_scalar_fast_metadata_clear`] above is.
#[inline]
pub(super) fn slot_type_constraint_possible(code: &CompiledCode, idx: usize) -> bool {
    // This chunk's own declaration of the slot proved it carries no
    // constraint (`my $s`): a same-named TYPED variable some loaded module
    // declared is another variable, and the per-name latch below cannot
    // tell them apart. Without this, one `my Str $s` in a module took
    // every untyped `$s ~= ...`, `$s++` and `my $s = ...` of the program
    // off its fast path (`use Cro::HTTP2::RequestParser`: `$s ~= 'a'` in a
    // loop cost 7x the bare program, #9170). The same fact
    // `native_typed_store_is_identity` already acts on for a plain store.
    if code.declared_constraint(idx) == DeclaredConstraint::Untyped {
        return false;
    }
    match code.locals_sym.get(idx).copied() {
        Some(sym) => crate::runtime::runtime_var_meta::env_type_constraint_seen_for(sym),
        None => crate::runtime::runtime_var_meta::env_type_constraint_seen(),
    }
}

/// Put the binding `new` a rebind just stored inside the binding cell
/// `cell`, returning the cell as the value the variable now holds, or
/// `None` when `new` already is that cell.
///
/// The rebind also decides the binding's writability on the cell, since
/// every holder of the binding shares it and the readonly registry's mark
/// for the name is undone when a rebinding routine returns (ADR-11142
/// §2.3, #9277). For a `$` variable (`scalar`):
///
/// - bound to a bare value, the value is seated in a readonly binding cell
///   of the kind rakudo refuses an assignment for (`$x := 42`, `$x :=
///   Int`, or `source_kind` when the value came from a readonly binding
///   such as a parameter), else in a plain container;
/// - bound to a container (`$x := $y`), the cell is writable, or readonly
///   for `source_kind` when the source binding is (`$x := $ro-param`).
///
/// An `@`/`%` rebind leaves the decision alone.
// Cost: O(c), c = binding cells chained in front of the new container.
pub(super) fn seat_in_binding_cell(
    new: Value,
    cell: crate::gc::Gc<crate::value::ContainerCell>,
    scalar: bool,
    source_kind: Option<crate::ast::ReadonlyKind>,
) -> Option<Value> {
    if matches!(new.view(), ValueView::ContainerRef(c) if crate::gc::Gc::ptr_eq(&c, &cell)) {
        // The store already wrote the new binding through the cell (a
        // by-name write to a unit lexical); only the decision is left.
        if scalar {
            let content = cell
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .clone();
            if content.is_container_ref() {
                cell.set_binding_decision(source_kind);
            } else {
                cell.set_binding_decision(crate::runtime::Interpreter::rebound_value_kind(
                    &content,
                ));
            }
        }
        return None;
    }
    let (container, decision) = rebound_container(new, scalar, source_kind);
    if scalar {
        cell.set_binding_decision(decision);
    }
    *cell
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner) = container;
    Some(Value::container_ref(cell))
}

/// The container a rebind to `new` leaves the variable holding, and the
/// writability decision of that binding (`None`: writable; `Some(kind)`:
/// readonly), as [`seat_in_binding_cell`] and
/// [`crate::runtime::Interpreter::unit_scope_lexical_rebind`] both need them. A container is
/// bound through to its innermost cell (its decision is the source's); a
/// bare value gets a fresh container, readonly for the kinds rakudo
/// refuses an assignment for.
// Cost: O(c), c = binding cells chained in front of `new`.
pub(super) fn rebound_container(
    new: Value,
    scalar: bool,
    source_kind: Option<crate::ast::ReadonlyKind>,
) -> (Value, Option<crate::ast::ReadonlyKind>) {
    if new.is_container_ref() {
        return (innermost_container(new), source_kind);
    }
    match source_kind
        .or_else(|| crate::runtime::Interpreter::rebound_value_kind(&new))
        .filter(|_| scalar)
    {
        Some(kind) => (
            Value::container_ref(crate::gc::Gc::new(
                crate::value::ContainerCell::new_readonly_binding(new, kind),
            )),
            None,
        ),
        None => (new.into_container_ref(), None),
    }
}

/// Peel binding cells off `v` (see `binding_cell_of`), returning the
/// container at the end of the chain.
pub(super) fn innermost_container(mut v: Value) -> Value {
    while let Some(cell) = crate::runtime::Interpreter::binding_cell_of(&v) {
        let inner = cell
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clone();
        v = inner;
    }
    v
}

fn name_is_attr_twigil(name: &str) -> bool {
    name.len() > 1 && name.starts_with(['!', '.'])
}

/// Whether `value` is exactly of the builtin value type `tc` names (`Int`,
/// `Str`, `Num`, `Bool`; for `Any`, a plain number, string or Bool), by a tag
/// test: an allomorph, a big integer or any other value answers `false`.
// Cost: O(1).
pub(super) fn builtin_value_type_exact(tc: &Value, value: &Value) -> bool {
    tc.as_str()
        .is_some_and(|name| builtin_value_type_exact_named(name, value))
}

/// [`builtin_value_type_exact`] for a type name already in hand.
// Cost: O(1).
pub(super) fn builtin_value_type_exact_named(tc: &str, value: &Value) -> bool {
    match tc {
        "Int" => value.as_int().is_some(),
        "Str" => value.is_str_value(),
        "Num" => value.as_num().is_some(),
        "Bool" => value.as_bool().is_some(),
        // A value no `Any` container changes or refuses. (`Mu`, a Junction,
        // `Nil` and a type object are the general check's.)
        "Any" => matches!(
            value.view(),
            ValueView::Int(_)
                | ValueView::BigInt(_)
                | ValueView::Num(_)
                | ValueView::Str(_)
                | ValueView::Bool(_)
                | ValueView::Rat(..)
                | ValueView::FatRat(..)
                | ValueView::BigRat(..)
                | ValueView::Complex(..)
        ),
        _ => false,
    }
}

/// `sym` with its leading sigil removed (`@a` -> `a`, `a` -> `a`), memoized per
/// symbol: the bare key a bind's readonly mark is set under.
// Cost: O(1) on a hit (one atomic load); one intern once per symbol.
fn sigilless_or_code_sym(sym: Symbol) -> Symbol {
    static BARE: crate::symbol::SymbolSymMemo = crate::symbol::SymbolSymMemo::new();
    BARE.get(sym, |text| {
        Symbol::intern(text.trim_start_matches(['$', '@', '%', '&']))
    })
}

/// Whether the slot holds a shared cell that itself carries what a `Nil`
/// resets it to (an `is default` value or an `of` type). The variable's name
/// may mean something else in the frame the alias is written from.
// Cost: O(1).
fn cell_answers_nil_reset(slot: &Value) -> bool {
    held_value_cell(slot).is_some_and(|cell| {
        cell.default_value().is_some() || crate::value::lookup_container_constraint(&cell).is_some()
    })
}

/// The container in `slot`, behind the binding cell a closure shares, if any.
// Cost: O(c), c = binding cells chained in front of it.
pub(super) fn held_value_cell(slot: &Value) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
    match slot.view() {
        ValueView::ContainerRef(cell) if Interpreter::binding_cell_of(slot).is_some() => {
            Some(Interpreter::value_cell_of(&cell))
        }
        ValueView::ContainerRef(cell) => Some(cell.clone()),
        _ => None,
    }
}
