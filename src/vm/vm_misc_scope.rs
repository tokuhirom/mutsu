use super::*;

/// What [`Interpreter::open_nested_declarations`] hid.
pub(super) struct NestedDeclarations {
    frame: crate::runtime::scope_stack::ScopeFrame,
    /// The block's names that the loop's body had not declared itself.
    own: Vec<Symbol>,
    /// The block's dynamic variables that the `gather` body around it had not
    /// declared itself.
    own_dynamics: Vec<Symbol>,
}

/// Whether an env key holds a part of the last match's result: `$/`, `$¢`,
/// `$0`, or `$<name>` (stored as `<name>`).
// Cost: O(n), n = the length of `name`.
fn is_match_result_name(name: &str) -> bool {
    crate::runtime::registration_class_body_exit::is_match_state_name(name)
        || (name.len() > 2 && name.starts_with('<') && name.ends_with('>'))
}

/// What the block an `OpCode::BlockScope` runs is; see the fields there.
#[derive(Clone, Copy)]
pub(super) struct BlockScopeKind {
    pub is_bare_block: bool,
    pub decont_result: bool,
    pub routine_body: bool,
    pub asks_result: bool,
}

impl Interpreter {
    /// Eagerly refresh any `our`-linked local slot when its package-qualified
    /// name is written (`$Foo::b = v` / `$::('Foo::b') = v`). An `our $b`
    /// declaration keeps a local slot (`b`) and a package var (`Foo::b`) linked
    /// via `our_locals`, but they are otherwise only reconciled at block exit;
    /// this makes the lexical alias `$b` see a package-qualified write inside the
    /// same block. No-op when the written name is not `our`-linked to a slot.
    ///
    /// Gated by [`Self::our_link_owner_in_scope`] for the same reason the reverse
    /// direction is (see [`Self::sync_our_package_var_from_local`]): the lexical
    /// alias only exists inside the owning package's scope, and the slot it was
    /// recorded against is shared with every same-named declaration in the code
    /// object. Without the gate, `module M { our @l }` followed by a mainline
    /// `my @l` made an external `@M::l = ...` write land on the mainline lexical.
    pub(crate) fn sync_our_local_from_qualified(
        &mut self,
        code: &CompiledCode,
        qualified_name: &str,
        val: &Value,
    ) {
        if code.our_locals.is_empty() {
            return;
        }
        // A sigil-less `our constant` is stored under the same qualified
        // spelling as a scalar; remember that this one is a term (#11877).
        for &slot in code.our_slots_of(qualified_name) {
            if code
                .locals
                .get(slot)
                .is_some_and(|name| crate::runtime::term_names::term_spelling(name).is_some())
            {
                self.lexicals
                    .our_table_mark_term(Symbol::intern(qualified_name), true);
            }
        }
        if !self.our_link_owner_in_scope(qualified_name) {
            return;
        }
        for &slot in code.our_slots_of(qualified_name) {
            if slot < self.locals.len() {
                self.locals[slot] = val.clone();
                if let Some(local_name) = code.locals.get(slot) {
                    let ln = local_name.clone();
                    self.env_mut().insert(ln, val.clone());
                }
            }
        }
    }

    /// Reverse companion of [`Self::sync_our_local_from_qualified`]: after a plain
    /// `SetLocal` into an `our`-linked slot (`our $x; ... $x = 1`), push the new
    /// value out to the package variable it aliases. `our` is an alias for a
    /// package var, so `$Foo::x` must see the write immediately — block-exit
    /// reconciliation is too late (and never happens at all for a module
    /// mainline, which is why an exported `our` variable read as Nil in the
    /// consumer). No-op for the overwhelmingly common code with no `our` locals.
    ///
    /// `code.our_locals` is keyed by LOCAL SLOT, and a slot is shared by every
    /// same-named declaration in the code object (`declare_local` is
    /// get-or-create by name; the §1.4 shadow-slot campaign is what would change
    /// that). An in-file `module M { ... }` body compiles INLINE into the
    /// enclosing frame, so `module M { our $x }` and a mainline `my $x` land on
    /// one slot — and this sync then pushed the mainline lexical's value out to
    /// `$M::x`. Two gates keep the link to the declaration it actually belongs
    /// to, both lexical facts rather than value guesses:
    ///
    /// * `is_vardecl` — a DECLARATION never reverse-syncs. A `my`/`state` is a
    ///   fresh lexical that is not a package variable at all, and an `our`
    ///   declaration publishes itself explicitly (`DeclareOurScalar`, or the
    ///   `SetGlobal`/`SetGlobalRaw` the compiler emits immediately after the
    ///   declaring `SetLocal` — the same place the `our_locals` entry is
    ///   pushed), so the sync is redundant there in every shape.
    /// * [`Self::our_link_owner_in_scope`] — an `our` variable's lexical alias
    ///   exists only inside its own package's scope, which `PackageScope`
    ///   brackets exactly. Once `module M { ... }` has exited,
    ///   `current_package` is back to `GLOBAL` and `M::x` is no longer reachable
    ///   by the bare name, so a later write to the shared slot is a different
    ///   variable.
    pub(crate) fn sync_our_package_var_from_local(
        &mut self,
        code: &CompiledCode,
        slot: usize,
        is_vardecl: bool,
    ) {
        if code.our_locals.is_empty() || is_vardecl {
            return;
        }
        // Nested in-file packages put several entries on one slot
        // (`module M { module N { our $x }; our $x }`), so pick the one whose
        // owner is in scope rather than the first by slot.
        let Some(qualified) = code
            .our_locals
            .iter()
            .find(|(s, name)| *s == slot && self.our_link_owner_in_scope(name))
            .map(|(_, name)| name.clone())
        else {
            return;
        };
        let Some(val) = self.locals.get(slot).cloned() else {
            return;
        };
        self.set_our_var(qualified.clone(), val.clone());
        self.env_mut().insert(qualified, val);
    }

    /// Whether the package that owns the `our_locals` entry `qualified` is the
    /// one whose lexical scope is executing right now.
    ///
    /// An `our` variable's bare lexical alias is created by its declaration and
    /// torn down when the declaring package block exits
    /// (`exec_package_scope_op` restores `env`/`locals`), so the owning package
    /// being in scope is exactly the condition for the alias to be live. A
    /// nested package is inside its parent's scope, so `M` also covers `M::N`
    /// and the mangled routine scopes (`M::&f/1`) sub bodies compile under.
    ///
    /// An entry with no `::` is a FILE-scope `our` — `qualify_our_variable_name`
    /// collapses `GLOBAL::x` to the bare `x` — whose lexical scope is the whole
    /// compilation unit, so it is always in scope.
    pub(super) fn our_link_owner_in_scope(&self, qualified: &str) -> bool {
        let Some(split) = crate::qualified::split_qualified_var(Symbol::intern(qualified)) else {
            // File-scope `our`: visible throughout the unit, nested packages
            // included.
            return true;
        };
        let owner = split.pkg.trim_start_matches(['$', '@', '%', '&']);
        // The current package is the owner or nested inside it.
        crate::qualified::package_ancestors(self.current_package_sym()).any(|p| p.as_str() == owner)
    }

    /// What an initializer of `Nil` leaves in the container of `our $x = Nil`:
    /// the container's default, as for `my $x = Nil` -- the declared type's type
    /// object (`our Int $x = Nil` holds `Int`, `our Mu $x = Nil` holds `Mu`),
    /// else `Any`. Assigning `Nil` resets a Scalar rather than storing a `Nil`
    /// in it, and the BEGIN prologue's static half of `our $x = 9` is exactly
    /// such a store (`phasers::split_var_decl` gives it a `Nil` initializer).
    ///
    /// A definite constraint (`our Int:D $x = Nil`) is left alone: that
    /// assignment is a type error, not a reset, and this op has no way to
    /// report one.
    // Cost: O(1) amortized (one constraint-name probe).
    fn our_scalar_nil_default(&mut self, name: &str) -> Value {
        match loan_env!(self, var_type_constraint(name)) {
            Some(constraint) if self.constraint_refuses_nil(&constraint) => Value::NIL,
            Some(constraint) if constraint != "Nil" => {
                self.typed_scalar_nil_seed_value(name, &constraint)
            }
            _ => Value::package(crate::symbol::wk::any()),
        }
    }

    /// `our $x = <expr>` for a plain untyped scalar (see `OpCode::DeclareOurScalar`
    /// for the exact eligibility gate): install ONE shared `ContainerRef` cell
    /// under the lexical local slot AND every runtime-visible name this package
    /// variable is addressed by, instead of two independent plain-value stores.
    ///
    /// This is the fix for `our $a = 1; $GLOBAL::a = 5;` leaving `$a` stale
    /// (`todo/tickets/our-var-and-its-package-name-are-two-slots.md`): once both
    /// names hold clones of the SAME cell, a write through either one is a
    /// write-through-`ContainerRef` at the existing generic chokepoints
    /// (`SetLocal`/`SetGlobal`'s `ContainerRef` fast paths, `GetLocal`/
    /// `GetGlobal`'s auto-deref) — no bespoke sync code needed, and critically
    /// no per-compilation-unit bookkeeping: `env`/`our_vars` are Interpreter-
    /// level state, so a `$GLOBAL::x` write compiled by a LATER `EVAL` (a fresh
    /// `CompiledCode` with no knowledge of this declaration's `our_locals`)
    /// still lands on the exact same cell.
    pub(super) fn exec_declare_our_scalar_op(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        qualified_idx: u32,
        constraint_idx: Option<u32>,
    ) {
        let idx = slot as usize;
        let raw = self.stack.pop().unwrap_or(Value::NIL);
        let local_name = code.locals[idx].clone();
        // A bodiless `our &name;` redeclaring a routine the package already has
        // (`our sub name {...}` elsewhere) names that routine: leave the slot to
        // it rather than shadowing it with an empty cell.
        if raw.is_nil()
            && let Some(bare) = local_name.strip_prefix('&')
            && !bare.is_empty()
            && self.resolve_function(bare).is_some()
        {
            self.locals[idx] = Value::NIL;
            return;
        }
        let raw = if raw.is_nil() && constraint_idx.is_some() {
            self.our_scalar_nil_default(&local_name)
        } else if raw.is_nil() {
            Value::package(crate::symbol::wk::any())
        } else {
            raw
        };
        let val = Self::itemize_scalar_store(&local_name, raw);
        let qualified = crate::vm::vm_value_helpers::const_str(code, qualified_idx).to_string();
        // A redeclaration of `our $x` (module re-eval'd, block re-entered,
        // loop body) names the SAME package container in Raku — reuse the
        // existing cell if the package store already has one under the
        // qualified name, so any alias established by an earlier declaration
        // (a closure, another compiled unit) keeps tracking this one instead
        // of going stale.
        // At file scope the qualified name IS the bare one, under which the env
        // may hold an enclosing `my $x`'s own cell: the package store, and the
        // `GLOBAL::` spelling written below, name the package's (#23620).
        let stored = if qualified == local_name {
            self.get_our_var(&qualified)
                .filter(|value| value.is_container_ref())
                .or_else(|| self.env().get(&format!("GLOBAL::{local_name}")).cloned())
        } else {
            // The body of a role runs again for each composition, in an env
            // of its own: the store has the variable of the type it declares.
            self.env()
                .get(&qualified)
                .cloned()
                .or_else(|| self.get_our_var(&qualified))
        };
        let existing_cell = match stored.as_ref().map(Value::view) {
            Some(ValueView::ContainerRef(arc)) => Some(arc.clone()),
            _ => None,
        };
        let cell = match existing_cell {
            Some(arc) => {
                arc.store(val);
                Value::container_ref(arc)
            }
            None => val.into_container_ref(),
        };
        // The declared type (`our Int $x`, registered just before this op) is
        // carried by the cell itself, so a write through the package-qualified
        // name (`$Pkg::x = "a"`) is checked like one through `$x` (ADR-0042).
        if let ValueView::ContainerRef(container) = cell.view() {
            if let Some(tc) = constraint_idx {
                crate::value::register_container_constraint_named(
                    &container,
                    crate::vm::vm_value_helpers::const_str(code, tc),
                    &if local_name.starts_with(['$', '@', '%', '&']) {
                        local_name.clone()
                    } else {
                        format!("${local_name}")
                    },
                );
            }
            container.set_binding_decision(None);
        }
        // The container is the variable's: `.VAR.name` through any alias of it
        // (a stash entry, a `:=` binding) reports the declared name.
        crate::value::name_container_cell(&cell, &local_name);
        self.locals[idx] = cell.clone();
        self.env_mut().insert(local_name.clone(), cell.clone());
        self.env_mut().insert(qualified.clone(), cell.clone());
        // At GLOBAL/root scope `Compiler::qualify_variable_name` collapses to
        // the bare name (a top-level `our $a` qualifies to plain "a", not
        // "GLOBAL::a"), so an explicit `$GLOBAL::x` access — from this
        // compilation unit or, importantly, a later `EVAL` — needs its own env
        // key seeded with the SAME cell to be found by the generic
        // write-through/read-deref chokepoints.
        if qualified == local_name {
            self.env_mut()
                .insert(format!("GLOBAL::{local_name}"), cell.clone());
        }
        // A declaration inside a REAL package publishes the cell under a
        // package-qualified key the module's own routines never spell out (a
        // sub body compiles under a mangled `Pkg::&sub/arity` scope, so `$x`
        // stays bare). Record the bare name so the bare-name read/write
        // chokepoints can find their way back to this cell — see
        // `vm_our_package_vars`. A file-scope `our $x` collapses `qualified`
        // to the bare name, has no package to reconstruct, and is skipped.
        if qualified != local_name {
            crate::runtime::cow_table_mut(&mut self.lexicals.our_scalar_cell_names)
                .insert(local_name);
        }
        // A sigil-less `our constant` is stored under the same qualified
        // spelling as a scalar; remember that this one is a term (#11877).
        if qualified != code.locals[idx]
            && crate::runtime::term_names::term_spelling(&code.locals[idx]).is_some()
        {
            self.lexicals
                .our_table_mark_term(Symbol::intern(&qualified), true);
        } else if !code.locals[idx].starts_with(['@', '%', '&', crate::term_names::TERM_PREFIX]) {
            // A `$` scalar's store key carries no sigil either; record it so
            // an uppercase-leading `our $Baz` lists as `$Baz` (#17364) and a
            // file-scope `our $foo` is no term `foo` (#24732).
            self.lexicals
                .our_table_mark_term(Symbol::intern(&qualified), false);
        }
        // Persist under the qualified key too, matching what every other
        // `our`/package-qualified store already does (stash introspection,
        // `::('name')` symbolic lookups).
        self.set_our_var(qualified, cell);
    }

    /// Whether `StateVarInit` on `slot` has nothing to do but its readonly
    /// unmark, given the value the store holds under the op's key: a lean
    /// anonymous `state $` (env-free, metadata unread:
    /// `opcode/state_slot_flags.rs`) whose slot already holds that very cell
    /// -- loaded at routine entry, or left by the loop body's previous
    /// iteration -- so there is nothing to coerce, mirror or publish (#7573).
    /// Never while threads share state cells, whose path re-resolves the
    /// cell. Bits, not views: the same cell is the same word.
    // Cost: O(1).
    #[inline]
    pub(super) fn lean_state_steady(
        &self,
        code: &CompiledCode,
        slot: usize,
        stored: &Value,
    ) -> bool {
        !self.threads.shared_vars_active
            && code.state_env_free.get(slot).copied().unwrap_or(false)
            && code.state_meta_unread.get(slot).copied().unwrap_or(false)
            && self
                .locals
                .get(slot)
                .is_some_and(|local| local.is_container_ref() && stored.same_binding(local))
    }

    /// An `@` / `%` variable's initializer that is a Seq whose values are
    /// not produced yet, run so its values can be copied in: a Seq over a
    /// lazy user iterator becomes a lazy array for an `@` variable, as the
    /// `my @a = ...` store makes it. Any other value is returned unchanged.
    // Cost: O(n) for a Seq that runs, n = its values; O(1) otherwise.
    fn reify_container_initializer_seq(
        &mut self,
        name: &str,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let Some(sigil @ ('@' | '%')) = name.chars().next() else {
            return Ok(value);
        };
        let value = self.own_seq_for_store(value, sigil)?;
        let ValueView::Seq(body) = value.view() else {
            return Ok(value);
        };
        // An itemized Seq is the array's one element, unread.
        if sigil == '@' && body.view().is_item() {
            return Ok(value);
        }
        crate::value::SeqBody::drop_grep_aliasing_if_unshared(&body);
        if name.starts_with('@')
            && body.needs_touch()
            && let Some(lazy_array) = self.lazy_array_from_seq(&body)?
        {
            return Ok(lazy_array);
        }
        if body.needs_touch() {
            let body = std::sync::Arc::clone(&body);
            self.pull_stored_seq(&value, &body)?;
        }
        Ok(value)
    }

    /// What `state T @a` first holds: a shaped source gives its elements to an
    /// array declared without a shape, and the elements are checked, converted
    /// and wrapped as those of `my T @a = ...` are (#23510). `has_own_shape`
    /// says that the shape of `init_val` is the declared one.
    // Cost: O(e) type checks, e = elements of a typed or shaped initializer.
    fn checked_state_array_initializer(
        &mut self,
        code: &CompiledCode,
        slot: usize,
        name: &str,
        init_val: Value,
        has_own_shape: bool,
    ) -> Result<Value, RuntimeError> {
        if !name.starts_with('@') {
            return Ok(init_val);
        }
        let init_val = match has_own_shape {
            true => init_val,
            false => self
                .assign_from_shaped(None, &init_val)?
                .unwrap_or(init_val),
        };
        let decl = self.local_store_decl(code, slot);
        if init_val.is_nil() || self.decl_type_constraint(decl, name).is_none() {
            return Ok(init_val);
        }
        let array = runtime::coerce_to_array(init_val);
        self.coerce_typed_container_assignment(decl, name, array, true)
    }

    /// The initializer of `state T %h`, its `Nil`s decayed and its keys and
    /// values checked as `my T %h = ...` does (#23288). Any other initializer
    /// is returned as it is.
    // Cost: O(e) type checks, e = entries of a typed hash's initializer.
    fn checked_state_hash_initializer(
        &mut self,
        code: &CompiledCode,
        slot: usize,
        name: &str,
        init_val: Value,
    ) -> Result<Value, RuntimeError> {
        if !name.starts_with('%') {
            return Ok(init_val);
        }
        let empty = match init_val.view() {
            ValueView::Hash(h) => h.map.is_empty(),
            ValueView::Array(items, _) => items.is_empty(),
            _ => false,
        };
        let decl = self.local_store_decl(code, slot);
        if empty
            || (!init_val.is_nil()
                && self.decl_type_constraint(decl, name).is_none()
                && self.decl_hash_key_constraint(decl, name).is_none())
        {
            if self.decl_hash_key_constraint(decl, name).is_none() {
                let stored = self.pairs_with_stored_keys(init_val)?;
                // The variable has a container for each value, also where the
                // initializer (a slurpy `*%v`) has none (#25394).
                let bare = matches!(stored.view(), ValueView::Hash(h) if h.bare_values);
                return Ok(match bare {
                    true => stored.detached_container_copy().unwrap_or(stored),
                    false => stored,
                });
            }
            return Ok(init_val);
        }
        let hash = self.coerce_hash_store_value(decl, name, init_val, None, true)?;
        self.coerce_typed_container_assignment(decl, name, hash, true)
    }

    /// The value `state $name = init` starts out with. `Nil` leaves the default
    /// of the variable, unless an `is default` trait that follows puts it there
    /// (`default_follows`).
    // Cost: O(1).
    fn state_scalar_initial(&self, name: &str, init: Value, default_follows: bool) -> Value {
        if default_follows {
            return init;
        }
        self.reset_nil_untyped_scalar(name, init)
    }

    /// What `state \x = EXPR` binds `x` to, given the value of `EXPR`: the
    /// Scalar of a `$` variable, else the value, with no Scalar of its own.
    // Cost: O(1) with the compiler's slot hint; O(l) else, l = frame locals.
    fn state_term_binding(&mut self, code: &CompiledCode, source: Value) -> Value {
        if !source.is_varref() {
            return source;
        }
        let holds_scalar = source
            .as_varref()
            .is_some_and(|(name, _, _)| !name.with_str(|n| n.starts_with(['@', '%', '&', '\\'])));
        self.stack.push(source);
        if holds_scalar {
            self.exec_capture_rw_arg_cell_op(code);
        }
        let bound = self.stack.pop().unwrap_or(Value::NIL);
        match bound.as_varref() {
            Some((_, inner, _)) => inner.clone(),
            None => bound,
        }
    }

    /// What a `state` variable holds when its declaration first runs: the
    /// initializer as `my` would store it, with the declared type on it.
    /// `types` are the key and value type of a hash.
    // Cost: O(n), n = elements of the initializer.
    fn state_initial_value(
        &mut self,
        name: &str,
        init_val: Value,
        types: (Option<String>, String),
        scalar_type_constraint: Option<&str>,
        has_own_shape: bool,
    ) -> Result<Value, RuntimeError> {
        let (key_type, value_type) = types;
        // Coerce @ variables to Array and % variables to Hash,
        // matching the behavior of SetLocal for these sigils. Like
        // SetLocal, the `=` initialization COPIES (container identity §3):
        // detach a backing node shared with the initializer so a later
        // `@foo[0]++` on the state var does not reach the source array
        // (`(state @foo) = @bar`, S04-declarations/state.t).
        let mut coerced = if name.starts_with('@') {
            let arr = runtime::coerce_to_array(init_val);
            // Same Nil-item decay as `SetLocal`'s `@` store (ADR-0049).
            named_state_container(
                name,
                self.decay_nil_elements_for_var_assign(name, arr)?
                    .detach_shared_container(),
            )
        } else if name.starts_with('%') {
            named_state_container(
                name,
                self.state_hash_initial(init_val, key_type.clone(), value_type.clone())?,
            )
        } else if matches!(init_val.view(), ValueView::Nil)
            && let Some(tc) = scalar_type_constraint
        {
            // A typed scalar declared with NO initializer reads as its type
            // object, not Nil (`state Int $u; $u.^name` is `Int`).
            // `SetVarType` seeds exactly that, for `state` as much as for
            // `my` -- but this op then installs the state store's value
            // over the seed, which is `Nil` on the first entry and the
            // persisted `Nil` on every later one, so the seed never
            // survived a single call. Applying it here instead makes the
            // PERSISTED value the type object from the start.
            //
            // A `state Int $x = 0` initializer is not Nil and still wins;
            // an untyped `state $s` has no constraint and stays Nil (read
            // back as `Any`); `state Int @a` / `%h` are handled by the
            // container tagging below, which this arm does not reach.
            // The slot's own type is the seed's base (ADR-21148).
            if !self.types.constraint_is_user_subset(tc)
                && let Some(native) = crate::vm::vm_var_type_user_site::native_nil_seed_value(tc)
            {
                native
            } else {
                self.typed_scalar_nil_seed_value_with_base(tc, Some(tc))
            }
        } else {
            // The cell is this `$` holder's `Scalar`: the initializer is
            // itemized exactly as a later `$x = %h` write through it is
            // (`state $x = %h; $x.raku` is `${...}`, ADR-0079).
            Self::itemize_scalar_store(
                name,
                self.state_scalar_initial(name, init_val, has_own_shape),
            )
        };
        // ADR-0042 slice 1 §3.1: a `state Int @a` container is boxed into
        // a `ContainerRef` cell unconditionally below (Track B slice 3),
        // but until now nothing tagged the ARRAY/HASH inside that cell
        // with its own `ContainerTypeInfo` the way a plain `my Int @a`
        // does — so enforcement worked only through the bare name `@a`
        // and not through a differently-named alias (`my @x := @a;
        // @x.push("s")`). Embed the declared constraint on the value
        // itself before it is wrapped, exactly like `my`'s
        // `register_var_container_type_metadata`.
        if (name.starts_with('@') || name.starts_with('%'))
            && let Some(value_type) = self.var_type_constraint(name)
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
                // The key type read before the initializer was built
                // (#21590): re-tagging without it would strip it again.
                key_type: if name.starts_with('%') {
                    key_type
                        .clone()
                        .or_else(|| self.var_hash_key_constraint(name))
                } else {
                    None
                },
            };
            coerced = self.tag_container_metadata(coerced, info);
        }
        Ok(coerced)
    }

    pub(super) fn exec_state_var_init_op(
        &mut self,
        code: &CompiledCode,
        slot: u32,
        base_key: crate::symbol::Symbol,
    ) -> Result<(), RuntimeError> {
        let init_val = self.stack.pop().unwrap_or(Value::NIL);
        let scoped_key = self.state_store_key(code, base_key);
        let slot_idx = slot as usize;
        let has_own_shape = self.shaped_decl_context().take();
        let name = &code.locals[slot_idx];
        // The slot's interned name, so the steady state below probes the env by
        // symbol instead of re-hashing the text for each probe.
        let name_sym = state_slot_name_sym(code, slot_idx);
        if name.starts_with('\\') {
            let bound = match self.lexicals.get_state_var(scoped_key).cloned() {
                Some(bound) => bound,
                None => {
                    let bound = self.state_term_binding(code, init_val);
                    self.set_state_var(scoped_key, bound.clone());
                    bound
                }
            };
            self.env_mut().insert_sym_noting(name_sym, bound.clone());
            self.locals[slot_idx] = bound;
            return Ok(());
        }
        // The first entry stores the initializer: a Seq that has not run yet
        // (`state @p = @t.grep(*.so)`) runs now, as for `my @p = ...`, or the
        // coercion below would copy out nothing.
        let init_val = if self.lexicals.get_state_var(scoped_key).is_none() {
            let init_val = self.reify_container_initializer_seq(name, init_val)?;
            let init_val = self.checked_state_array_initializer(
                code,
                slot_idx,
                name,
                init_val,
                has_own_shape,
            )?;
            self.checked_state_hash_initializer(code, slot_idx, name, init_val)?
        } else {
            init_val
        };
        // A `state` declaration names a fresh variable of THIS frame, whatever
        // the readonly registry says about a same-named binding further up the
        // call stack (`sub t($p) { f() }` with `sub f { state $p = 1; $p = 2 }`
        // refused the store as "readonly variable"). `my` clears it at its
        // `SetLocal` declaration; `state` needs it on every call, since the
        // guard skips its initializer after the first. The unmark is journaled
        // per frame, so the caller's own mark comes back on return.
        self.lexicals.unmark_readonly_sym(name_sym);
        // A lean anonymous `state $` in its steady state: re-installing the
        // cell the slot already holds only cloned and released it (#7573).
        if self
            .lexicals
            .get_state_var(scoped_key)
            .is_some_and(|stored| self.lean_state_steady(code, slot_idx, stored))
        {
            return Ok(());
        }
        // A type-constrained state scalar lives in a cell too (like untyped
        // scalars since #5959), with the constraint registered ON the cell so
        // the `ContainerRef` write chokepoint re-checks it
        // (`coerce_container_cell_store` — the same side table `my T $`
        // anonymous typed scalars use). One carve-out remains: a NATIVE ARRAY
        // type (`state buf32 $w`) holds a Buf whose element-assignment path
        // (`$w[$j] = ...` — Digest's SHA2) must see the Buf, not a cell, so it
        // keeps the plain store. `Mu` is universal — no constraint to check.
        // An object-hash declaration (`state %h{Any} = ...`): its key type
        // and value type, so the initializer's pairs keep their key objects
        // as `my %h{Any} = ...` does (#21590, Getopt::Long).
        let (key_type, value_type) = if name.starts_with('%') {
            let key = crate::runtime::hash_key_type_of(&self.locals[slot_idx])
                .or_else(|| self.var_hash_key_constraint_sym(name, name_sym));
            let value = self
                .var_type_constraint_sym(name_sym)
                .map(|tc| {
                    crate::runtime::types::split_object_hash_constraint(&tc)
                        .0
                        .to_string()
                })
                .unwrap_or_else(|| "Any".to_string());
            (key, value)
        } else {
            (None, String::new())
        };
        let scalar_type_constraint: Option<String> = (!name.starts_with('@')
            && !name.starts_with('%')
            && crate::runtime::runtime_var_meta::env_type_constraint_seen())
        .then(|| {
            // Until the store below, the name may still be bound to what
            // another variable of the name was (#25692).
            self.rebound_declared_type(name)
                .or_else(|| self.held_slot_scalar_type(code, slot_idx, name))
        })
        .flatten()
        .filter(|t| t != "Mu");
        let type_constrained_scalar = scalar_type_constraint.as_deref().is_some_and(|t| {
            t.starts_with("buf") || t.starts_with("blob") || t.starts_with("array[")
        });
        // Track C: while a thread is running, a user `state` variable lives in a
        // shared `ContainerRef` cell (keyed in shared_vars) so concurrent calls
        // to the same routine across threads — `await (^3).map: { start f() }`
        // where `f` has `state $n` — share one live cell. The cell makes the
        // increment atomic (the ContainerRef inc/dec chokepoint) and visible to
        // the parent after `await`. `StateVarInit` is emitted only for genuine
        // `state` declarations, so `ff`/`fff`/smart-match internal state (which
        // uses `set_state_var` directly, never a cell) is unaffected.
        let val = if self.threads.shared_vars_active {
            // Seed the shared cell from any value the local snapshot already
            // holds (state mutated before the first thread spawned), else from
            // this declaration's initializer.
            let initial = match self.lexicals.get_state_var(scoped_key).cloned() {
                Some(stored) => stored,
                None => self.state_initial_value(
                    name,
                    init_val,
                    (key_type, value_type),
                    scalar_type_constraint.as_deref(),
                    has_own_shape,
                )?,
            };
            // The cross-thread cell key must be stable across mutsu's two
            // compilations of the same routine (the registered body `&f` and the
            // on-the-fly multi-candidate body `&f/0` reach `state $n` under
            // different `current_package` suffixes and opcode positions, so
            // `scoped_key` alone differs between `start f()` and a direct `f()`).
            // Normalize away the `/<n>` candidate suffix and the trailing
            // `@<ip>` position so both paths share one cell.
            let shared_key = Self::shared_state_cell_key(scoped_key);
            let cell = self
                .threads
                .get_or_init_shared_state_cell(&shared_key, initial);
            if let Some(tc) = &scalar_type_constraint
                && let ValueView::ContainerRef(arc) = cell.view()
            {
                crate::value::register_container_constraint(&arc, tc);
            }
            // Keep the local store pointing at the cell too, so the exit-time
            // writeback and any non-cell reader observe the same Arc.
            self.set_state_var(scoped_key, cell.clone());
            cell
        } else if let Some(stored) = self.lexicals.get_state_var(scoped_key) {
            let stored = stored.clone();
            // Track B slice 3: upgrade a plain stored value to a cell (a value
            // written by a pre-cell `set_state_var` plain insert), so every
            // reader from here on shares one container. Scalars included: a
            // `state $n` written with plain `=` used to write only the local
            // slot while the exit persist read the stale env copy, so the
            // counter never accumulated (t/state-scalar-plain-assignment.t).
            if !stored.is_container_ref() && !type_constrained_scalar {
                let cell = stored.into_container_ref();
                if let Some(tc) = &scalar_type_constraint
                    && let ValueView::ContainerRef(arc) = cell.view()
                {
                    crate::value::register_container_constraint(&arc, tc);
                }
                self.set_state_var(scoped_key, cell.clone());
                cell
            } else {
                stored
            }
        } else {
            let coerced = self.state_initial_value(
                name,
                init_val,
                (key_type, value_type),
                scalar_type_constraint.as_deref(),
                has_own_shape,
            )?;
            // Track B slice 3: a `state @a` / `state %h` aggregate lives in a
            // shared `ContainerRef` cell in ALL modes, not just under an active
            // thread context. Every closure created in the declaring routine
            // captures the CELL, so sibling closures from the same factory
            // share one live container exactly like raku (`mk()` twice used to
            // give 1,1,2 instead of 1,2,3: each closure env froze its own
            // aggregate snapshot). Scalars live in a cell too (2026-08-06):
            // "box-on-capture will share them" only covers variables some
            // closure captures — an uncaptured `state $n` written with plain
            // `=` wrote only the local slot while the exit persist read the
            // stale env copy, so the counter reset on every call
            // (t/state-scalar-plain-assignment.t). The cell makes slot, env
            // and the state store one storage location, the same soundness
            // argument as the aggregate case. Type-constrained scalars keep
            // the plain store — see `type_constrained_scalar` above.
            let val = if type_constrained_scalar {
                coerced
            } else {
                let cell = coerced.into_container_ref();
                // A typed state scalar's constraint rides ON the cell, so the
                // ContainerRef write chokepoint re-checks it on every `=`.
                if let Some(tc) = &scalar_type_constraint
                    && let ValueView::ContainerRef(arc) = cell.view()
                {
                    crate::value::register_container_constraint(&arc, tc);
                }
                cell
            };
            self.set_state_var(scoped_key, val.clone());
            val
        };
        // The container is this variable's, wherever a store reaches it from.
        if !name.starts_with(['@', '%']) {
            crate::value::name_container_cell(&val, name);
        }
        // A slot nothing reads by name (`opcode/state_slot_flags.rs`) is not
        // mirrored into the env at all: the slot and the state store already
        // share this cell, and in a routine's fresh call scope the insert was
        // what allocated the scope's table, which the return then dropped
        // (#7573).
        if !code.state_env_free.get(slot_idx).copied().unwrap_or(false) {
            // Only insert into env if the value differs from what's already
            // there. This avoids triggering Arc::make_mut deep clone on the
            // CoW env when the state variable is already initialized with the
            // same value (common case in tight loops). For a celled aggregate
            // the comparison must be CELL IDENTITY, not `PartialEq` --
            // `Value::eq` derefs `ContainerRef`, so a fresh cell holding `[]`
            // compares equal to the plain `[]` that the decl op pre-seeded in
            // env, and the cell would never reach env (every name-based
            // reader/writer would then use the detached plain snapshot, e.g.
            // `state @a; @a = 9,8` right after init read back as empty).
            let in_env = self.env().get_sym(name_sym);
            // The steady state holds this very word (the same cell, the same
            // flavour): a bit comparison answers it without building two views.
            let needs_env_insert = if in_env.is_some_and(|e| e.same_binding(&val)) {
                false
            } else {
                match (val.view(), in_env.map(Value::view)) {
                    (ValueView::ContainerRef(cell), Some(ValueView::ContainerRef(existing))) => {
                        !crate::gc::Gc::ptr_eq(&cell, &existing)
                    }
                    (ValueView::ContainerRef(_), _) => true,
                    _ => in_env != Some(&val),
                }
            };
            if needs_env_insert {
                self.env_mut().insert_sym_noting(name_sym, val.clone());
            }
        }
        // A state variable held in a cell needs no metadata entry: the slot,
        // the env and the state store share the cell, so a closure's write
        // reaches the store through it, and a closure's `:=` rebinds only its
        // own view, as in rakudo (#22366). Only a plain-stored one (a native
        // buffer type, `state buf8 $b`) is copied back at a closure's exit.
        let celled = val.is_container_ref();
        // The slot takes the value last, by move: the steady state (the env
        // already holds this cell) then clones and releases the cell once
        // instead of twice per execution (#7573).
        self.locals[slot_idx] = val;
        // An anonymous state variable no closure has free has no reader for
        // its metadata entry (`opcode/state_slot_flags.rs`).
        if celled
            || code
                .state_meta_unread
                .get(slot_idx)
                .copied()
                .unwrap_or(false)
        {
            return Ok(());
        }
        // Store metadata mapping variable name to its state storage key.
        // Closures that capture this variable can use this to update state
        // storage when they modify the variable.
        let meta_key = crate::runtime::runtime_var_meta::state_meta_key_for_sym(name_sym);
        // The steady state finds the entry already there: compare against the
        // key text without building the display string (an unscoped key is its
        // own text).
        let meta_current = matches!(
            self.env().get_sym(meta_key).map(Value::view),
            Some(ValueView::Str(current)) if Self::state_key_display_is(scoped_key, current.as_str())
        );
        if !meta_current {
            self.env_mut()
                .insert_sym_noting(meta_key, Value::str(Self::state_key_display(scoped_key)));
        }
        Ok(())
    }

    /// Run `[ip+1..body_end)` with the routine registry saved and restored, so a
    /// `sub` declared inside stops being callable when the range ends. See
    /// `OpCode::RoutineScope`.
    // Cost: amortized O(1) per execution plus the body: O(1) when the body
    // declares no routine, and in the steady state of a repeated call that does
    // (see `restore_routine_registry_impl`); O(R) on a first run or a memo miss,
    // R = routine-registry entries.
    pub(super) fn exec_routine_scope_op(
        &mut self,
        code: &CompiledCode,
        body_end: u32,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let end = body_end as usize;
        let stack_base = self.stack.len();
        let resume_ip = self.clause_gather_resume(code, *ip);
        let snapshot = self.open_routine_region(code, *ip, resume_ip.is_some());
        let start = resume_ip.unwrap_or(*ip + 1);
        let mut result =
            self.as_resumable_construct(|vm| vm.run_range(code, start, end, compiled_fns));
        // A suspended body goes on from where it stopped, with its subs.
        let suspended = matches!(&result, Err(e) if super::vm_try_catch_gather::is_suspension(e));
        if suspended {
            result = result.map_err(|e| {
                let body_stack = self.suspended_body_stack(&e, code, stack_base);
                self.park_try_catch_gather_suspend(code, *ip, end, e, body_stack)
            });
        }
        // Restore on the error path too: a `return`/`die` escaping the body must
        // still unwind the declarations it made.
        self.close_routine_region(code, *ip, snapshot, suspended);
        result?;
        *ip = end;
        Ok(())
    }

    /// Run [ip+1..body_end) with a lexical import scope saved and restored.
    /// use is runtime-executed in callable bodies, but its registry effects
    /// are lexical to that body. Restore the scope on both success and error so
    /// an escaping return or exception cannot leak imported routines.
    pub(super) fn exec_import_scope_op(
        &mut self,
        code: &CompiledCode,
        body_end: u32,
        region_key: Symbol,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let end = body_end as usize;
        self.push_import_scope();
        if let Some(scope) = self.module.import_scope_stack.last_mut() {
            scope.region = Some(region_key);
            scope.block_end = Some(body_end);
        }
        // The region's imports bind in an env layer of their own, dropped with
        // the region on every exit path: no key list and no restore
        // (ADR-14140).
        let region = self.open_import_region();
        let result = self.run_range(code, *ip + 1, end, compiled_fns);
        // LEAVE phasers a `use` in the body attached to this scope
        // (`runtime::attach_target`) run before the imports roll back, on
        // every exit path. A body that died keeps its own error.
        let phasers = self.module.take_import_scope_leave_phasers();
        let leave = if phasers.is_empty() {
            Ok(())
        } else {
            self.run_attached_leave_phasers(phasers)
        };
        self.pop_import_scope();
        self.close_import_region(region);
        result?;
        leave?;
        *ip = end;
        Ok(())
    }

    /// Hide the enclosing loop's (or branch's) record of the variables its own
    /// body declares, for a nested block that takes back its own declarations
    /// (`declared`): noted there, a block's `my $x` would make the loop's exit
    /// undo what the iterations wrote to the enclosing `$x` that it hides
    /// (`for ^2 { $x++; { my $x = 9 } }`, #23440).
    // Cost: O(1) outside a loop or branch, else O(d), d = names declared.
    pub(super) fn open_nested_declarations(
        &mut self,
        declared: impl Iterator<Item = Symbol>,
    ) -> NestedDeclarations {
        let loop_set = self.topic_state.loop_local_vars.last();
        let gather_body = self.async_state.gather_body_dynamics.as_ref();
        let (mut own, mut own_dynamics) = (Vec::new(), Vec::new());
        if loop_set.is_some() || gather_body.is_some() {
            for name in declared {
                if loop_set.is_some_and(|set| !set.contains(&name)) {
                    own.push(name);
                }
                if gather_body.is_some_and(|body| !body.names.contains(&name)) {
                    own_dynamics.push(name);
                }
            }
        }
        NestedDeclarations {
            frame: self.topic_state.loop_local_saved_env.push_frame(),
            own,
            own_dynamics,
        }
    }

    /// End what [`Self::open_nested_declarations`] opened: the names that only
    /// the nested block declared are not the loop's any more.
    // Cost: O(d), d = those names.
    pub(super) fn close_nested_declarations(&mut self, nested: NestedDeclarations) {
        self.topic_state
            .loop_local_saved_env
            .pop_frame(nested.frame);
        if let Some(set) = self.topic_state.loop_local_vars.last_mut() {
            for name in &nested.own {
                set.remove(name);
            }
        }
        if let Some(body) = &mut self.async_state.gather_body_dynamics {
            body.names
                .retain(|name| !nested.own_dynamics.contains(name));
        }
    }

    /// Run a bare block, whose declarations are its own and not those of a
    /// loop or branch around it.
    // Cost: as `exec_block_scope_op_inner`.
    pub(super) fn exec_block_scope_op(
        &mut self,
        code: &CompiledCode,
        bounds: [u32; 7],
        kind: BlockScopeKind,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let facts = code.block_range_facts(*ip, bounds[6] as usize);
        let nested =
            self.open_nested_declarations(facts.declared_names.iter().map(|&(name, _)| name));
        let result = self.exec_block_scope_op_inner(code, bounds, kind, ip, compiled_fns);
        self.close_nested_declarations(nested);
        result
    }

    // Cost: O(w + d) per execution plus the body, w = names the block wrote by name
    // (the exit merges only its block tier), d = names it declared (their slots are
    // reset, each checked against the block's p protected further-out slots, so
    // O(d * p) with p = 0 unless the block re-shadows a name). The block's
    // declaration facts are computed once per chunk (`block_range_facts`), and the
    // routine-registry snapshot is O(1) with an O(1) restore when the block changed
    // no routine table; a block that does declare a routine restores in amortized
    // O(1) through the registry transition memo (O(R) on a first run or a memo
    // miss, R = routine-registry entries). The alias sync is O(min(a, A)), a =
    // `:=` alias keys the program has ever bound, A = alias keys this chunk's
    // slots carry (`sync_block_exit_alias_targets`).
    fn exec_block_scope_op_inner(
        &mut self,
        code: &CompiledCode,
        bounds: [u32; 7],
        kind: BlockScopeKind,
        ip: &mut usize,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let [
            pre_end,
            enter_end,
            body_end,
            keep_start,
            undo_start,
            post_start,
            end,
        ] = bounds;
        let pre_start = *ip + 1;
        let enter_start = pre_end as usize;
        let body_start = enter_end as usize;
        let queue_start = body_end as usize;
        let keep_start = keep_start as usize;
        let undo_start = undo_start as usize;
        let post_start = post_start as usize;
        let end = end as usize;
        // ADR-0018 BlockScope restore: declaration opcodes carry the exact
        // lexical slot owned by this block. Keep that identity through cleanup
        // instead of broadcasting a name-keyed env value to every same-named
        // slot in the frame. A block-scoped `our $x` (`DeclareOurScalar`) owns
        // its slot the same way `SetLocalDecl` does: the LEXICAL alias is
        // scoped to this block (Nil'd on exit below), while the
        // package-qualified cell it shares persists in `env`/`our_vars`.
        //
        // A `state` declaration inside this block is NOT a block-local `my`:
        // its storage (the state store's shared cell) outlives the block, and
        // an enclosing loop's `sync_state_locals_in_range` persists the
        // slot/env value back through that cell after the block exits.
        // Treating it as a fresh block-local Nil'd the slot on exit, so the
        // sync wrote Nil THROUGH the shared cell and every iteration of
        // `{ state $n = 0; $n = $n + 1 } for 1..3` restarted from Nil
        // (1 1 1 instead of 1 2 3). So state slots are excluded from the exit
        // resets.
        //
        // `binds_own_topic`: only a block that binds a topic of its own makes
        // `$_` block-scoped, so that it is not written back on exit (see the
        // restore loop below).
        //
        // All three are facts of the block's ops, computed once per chunk
        // (`CompiledCode::block_range_facts`), not by a scan per entry (#9170).
        let facts = code.block_range_facts(*ip, end);
        // A suspended lazy-gather pull re-enters the block where it stopped:
        // PRE and ENTER have run (#18259 does the same for a `do` block).
        let resume_ip = self.async_state.take_try_catch_gather_resume(code, *ip);
        let inline_slot_write_gen_at_entry = self.control.inline_slot_write_gen;
        let owned_slots = &facts.owned_slots;
        let state_slots = &facts.state_slots;
        let binds_own_topic = facts.binds_own_topic;
        let routine_snapshot = self.open_routine_region(code, *ip, resume_ip.is_some());
        // The block's by-name writes go to a tier of their own, chained over the
        // enclosing env, so the exit below merges back just those writes instead
        // of diffing the whole visible env against a saved copy (#9170).
        let block_tier = self.open_block_env_tier();
        // Under shadow slots (default) the block exit uses a targeted Nil-reset of
        // just the block's own fresh declarations, so no whole-`locals` snapshot
        // is taken (lexical-slot endgame slice 3). The `MUTSU_NO_SHADOW_SLOTS`
        // opt-out lacks distinct shadow slots, so it still needs the full
        // snapshot both to restore `locals` on exit and to back `$OUTER::`.
        let shadow_slots = crate::compiler::shadow_slots_active();
        let saved_locals = if shadow_slots {
            None
        } else {
            Some(self.locals.clone())
        };
        let prior_marks: Vec<_> = facts
            .declared_names
            .iter()
            .filter_map(|&(sym, marks)| {
                let kind = self.lexicals.readonly_kind_sym(sym);
                (marks || kind.is_some()).then_some((sym, kind))
            })
            .collect();
        // `$_ := $param` in the block marks the name `_`; the enclosing topic
        // comes back at the exit, so its mark does too.
        let topic_mark =
            binds_own_topic.then(|| self.lexicals.readonly_kind_sym(crate::symbol::wk::topic()));
        let once_scope = self.control.next_once_scope_id();
        // Track variables declared within this block scope.
        self.lexicals
            .block_declared_vars
            .push(crate::runtime::NameSet::default());
        // Push saved locals for $OUTER:: variable access.
        //
        // Under shadow slots (default) an in-frame `$OUTER::x` resolves through
        // the compiler-baked outer slot directly against the LIVE `locals`
        // (`get_outer_var`'s shadow fast path), and a cross-frame one resolves
        // against the captured `__mutsu_outer::` env — neither consults this
        // snapshot. So push an *empty* frame: it keeps the stack-depth
        // bookkeeping every `OUTER::` depth calculation relies on, while the
        // `slot < saved.len()` guard in `get_outer_var` makes the snapshot path a
        // no-op that falls through to those two paths. This drops the per-block
        // O(locals) clone on the default build (lexical-slot endgame slice 2).
        // The `MUTSU_NO_SHADOW_SLOTS` opt-out has no baked outer slot and still
        // needs the real snapshot.
        if shadow_slots {
            self.outer_scope_locals.push(Vec::new());
        } else {
            self.outer_scope_locals
                .push(saved_locals.as_ref().expect("opt-out snapshot").to_vec());
        }
        // Baseline for the ENTER-result stack: any value captured by this block's
        // ENTER section (PushEnterResult) must be cleared on exit even if the body
        // throws before reaching LoadEnterResult, so no stale value leaks upward.
        let enter_result_base = self.enter_result_stack.len();

        // Run PRE phasers first (before ENTER)
        if resume_ip.is_none() {
            self.run_range(code, pre_start, enter_start, compiled_fns)?;
        }

        // A genuine bare block `{ ... }` is a Raku callframe: a backtrace captured
        // while executing inside it (e.g. a `fail`/`die` in a sub called here)
        // must include an anonymous frame for this block. Record the routine-stack
        // depth so the cleanup below can drop this frame and any frames leaked by
        // a nested bare block whose body threw past its own cleanup.
        let routine_base = self.routine_stack_len();
        if kind.is_bare_block {
            let call_line = self.current_source_line();
            let call_file = self.executing_source_file_sym();
            // An inlined bare block belongs to its enclosing routine.
            self.push_inlined_block_frame(self.current_package_sym(), call_line, call_file);
        }

        let enter_result = if resume_ip.is_none() {
            self.run_range(code, enter_start, body_start, compiled_fns)
        } else {
            Ok(())
        };
        self.control.push_once_scope(once_scope);
        self.push_block_scope_depth();
        self.types.push_lexical_class_scope();
        self.types.push_enum_scope();
        let stack_base = self.stack.len();
        let topic_before = self.topic_state.last_topic_value.clone();
        let end_phaser_mark_before = self.control.end_phaser_capture_mark();
        // What the body's own `temp` and `let` save is above this mark.
        let let_mark = self.control.let_saves_len();
        // If ENTER died, skip the body but still run LEAVE phasers
        let mut body_result = if let Err(e) = enter_result {
            Err(e)
        } else if let Some(resume_ip) = resume_ip {
            let saves = std::mem::take(&mut self.async_state.gather_resume_kept.let_saves);
            self.resume_let_saves(&saves);
            self.reenter_suspended_block(code, &facts);
            self.as_resumable_construct(|vm| {
                vm.run_range(code, resume_ip, queue_start, compiled_fns)
            })
        } else {
            self.as_resumable_construct(|vm| {
                vm.run_range(code, body_start, queue_start, compiled_fns)
            })
        };
        // A bounded pull of a lazy `gather` stops at a `take` in the block. The
        // block has not ended: no phaser runs, and its variables keep their
        // values for the pull that continues it.
        let suspension = match &body_result {
            Err(e) => self.block_suspension(e, code, stack_base, &facts),
            Ok(()) => None,
        };
        let suspended = suspension.is_some();
        // A routine that returns no container hands its caller the tail's
        // VALUE: read it through its container now, so a LEAVE/KEEP phaser
        // that writes through that container (`Cfg.level = "info"` after
        // `Cfg.level = "trace"; Cfg.level`) cannot change it (#15491).
        if kind.decont_result
            && body_result.is_ok()
            && self.stack.len() > stack_base
            && let Some(top) = self.stack.last_mut()
            && top.is_container_ref()
        {
            *top = top.deref_container();
        }
        let body_value = if self.stack.len() > stack_base {
            self.stack.last().cloned()
        } else if self.topic_state.last_topic_value != topic_before {
            self.topic_state.last_topic_value.clone()
        } else {
            None
        };
        let ran_undo =
            !crate::vm::vm_misc_block::should_run_success_queue(&body_result, body_value.clone())
                || matches!(&body_result, Err(e) if e.is_return() && !kind.routine_body
            || self.return_passes_through_innermost_routine(e));

        // `temp` and `let` end with the body: the phasers of the exit see what
        // the variables get back.
        if !suspended && self.control.let_saves_len() > let_mark {
            let success = crate::vm::vm_misc_block::should_run_success_queue(
                &body_result,
                body_value.clone(),
            );
            loan_env!(self, resolve_let_saves_on_success(let_mark, success));
            self.apply_pending_rw_writeback(code);
        }

        // Set $! before LEAVE/UNDO phasers run so they can see the exception
        if let Err(ref e) = body_result
            && crate::vm::vm_misc_block::is_exceptional_block_exit(e)
        {
            let err_val = e.exception_value();
            self.env_mut().assign_error_var(err_val.clone());
            for (i, name) in code.locals.iter().enumerate() {
                if name == "!" {
                    self.locals[i] = err_val;
                    break;
                }
            }
        }

        let compunit_superseded = self
            .control
            .compunit_leave_frames
            .last()
            .is_some_and(|frame| frame.superseded);
        let mut queue_res = if compunit_superseded || suspended {
            Ok(())
        } else if !ran_undo {
            self.run_take_deferring_handler(|vm| {
                vm.run_leave_queue_guarded(code, keep_start, undo_start, compiled_fns)
            })
        } else {
            self.run_take_deferring_handler(|vm| {
                vm.run_leave_queue_guarded(code, undo_start, post_start, compiled_fns)
            })
        };
        // LEAVE phasers a `use` attached to the scope this block is the body of
        // (`runtime::attach_target`) run here, still inside the block: the
        // dynamic variables the module exported are the block's own.
        if !compunit_superseded
            && !suspended
            && self
                .module
                .import_scope_stack
                .last()
                .is_some_and(|scope| scope.block_end == Some(bounds[6]))
        {
            let attached = self.module.take_import_scope_leave_phasers();
            if !attached.is_empty() {
                let res = self.run_attached_leave_phasers(attached);
                if queue_res.is_ok() {
                    queue_res = res;
                }
            }
        }

        // Choosing between KEEP and UNDO asked the block's value whether it is
        // defined, which handles a Failure. A `fail` or a `return` is the value
        // of the routine alone: it only passes through an inner block.
        if kind.asks_result && !suspended {
            let asked = match &mut body_result {
                Ok(()) => body_value.as_ref(),
                Err(_) if !kind.routine_body => None,
                Err(e) if e.is_fail() => {
                    e.fail_handled = true;
                    None
                }
                Err(e) => e.return_value.as_ref(),
            };
            if let Some(value) = asked.map(Value::deref_container)
                && crate::value::failure_class::is_failure_value(&value)
            {
                value.mark_failure_handled();
            }
        }

        // Run POST phasers after LEAVE (regardless of success/failure path)
        // Set $_ to the return/result value so POST can inspect it
        // Set $! to the exception if the body threw one
        if post_start < end && !suspended {
            let post_topic = match &body_result {
                // An implicit routine result is left on the value stack; it
                // does not update `last_topic_value` like an explicit return.
                // `body_value` captures either form before LEAVE phasers run.
                Ok(()) => body_value.clone().unwrap_or_else(|| {
                    self.topic_state
                        .last_topic_value
                        .clone()
                        .unwrap_or(Value::NIL)
                }),
                Err(e) => e.return_value.clone().unwrap_or(Value::NIL),
            };
            self.env_mut().insert("_".to_string(), post_topic.clone());
            // Also update the local slot for $_ if present
            for (i, name) in code.locals.iter().enumerate() {
                if name == "_" {
                    self.locals[i] = post_topic;
                    break;
                }
            }
            // If the body threw an exception, set $! so POST can see it
            if let Err(ref e) = body_result
                && crate::vm::vm_misc_block::is_exceptional_block_exit(e)
            {
                let err_val = e.exception_value();
                self.env_mut().assign_error_var(err_val.clone());
                // Also update the local slot for $! if present
                for (i, name) in code.locals.iter().enumerate() {
                    if name == "!" {
                        self.locals[i] = err_val;
                        break;
                    }
                }
            }
        }
        let post_res = if suspended {
            Ok(())
        } else {
            self.run_range(code, post_start, end, compiled_fns)
        };

        self.close_routine_region(code, *ip, routine_snapshot, suspended);

        // Pop the block-declared variables set.
        let block_declared = self.lexicals.block_declared_vars.pop().unwrap_or_default();
        // Pop the outer scope locals snapshot.
        self.outer_scope_locals.pop();

        // Update captured envs of END phasers registered during this block
        // so they see the final values of block-scoped variables (which will
        // be removed from env when the block scope is restored below).
        if self.control.end_phaser_capture_mark() > end_phaser_mark_before {
            // The full visible view: under a block tier `self.env()` iterates
            // only the block's own writes.
            let current = self.env().flattened();
            self.control
                .update_end_phaser_envs(end_phaser_mark_before, &current, &block_declared);
        }
        let closed = self.close_block_env_tier(block_tier);
        // A `my class` is lexical: its bare binding dies with the block, so it is
        // exempt from the "a Package declared in a block stays visible" rule
        // below. Without this the binding outlived the block and `{ my class B
        // { } }; B.new` resolved instead of reporting an undeclared name.
        let lexical_class_names: Vec<String> = self.types.lexical_class_scope_names().to_vec();
        // `restored_env` starts as the entry env and takes the writes that
        // propagate. Membership in the entry env is asked of it directly (a key
        // is only ever tested before its own insert), except for the keys that
        // were NOT there on entry and propagated anyway, which `fresh_keys`
        // remembers for the `our` refresh below.
        let mut restored_env = closed.base;
        let mut fresh_keys: Vec<Symbol> = Vec::new();
        let no_strict = Self::env_is_no_strict(&restored_env);
        for (k, v) in closed.writes.iter() {
            let (k, v) = (*k, v.clone());
            // `use strict` / `no strict` hold to the end of the block.
            if Self::is_strict_pragma_mark(k) {
                continue;
            }
            let in_saved = restored_env.contains_key_sym(k);
            if !in_saved {
                fresh_keys.push(k);
                // Under `no strict` a variable the block used without
                // declaring it is the package's, not the block's: it stays
                // visible after the block and lands in the package store
                // (#10622).
                if no_strict
                    && !block_declared.contains(&k)
                    && self.persist_no_strict_package_var(k, &v)
                {
                    restored_env.insert_sym(k, v);
                    continue;
                }
            }
            // `$!` is implicitly declared in EVERY Raku scope, and a `try`/CATCH
            // in a nested block assigns the one the enclosing scope sees too:
            // `{ try die("b") }; say $!` prints `b` in rakudo. mutsu only stores
            // the env key once something has written it, so a `try` in a block
            // that runs before any outer `try` created a `!` key would otherwise
            // be dropped here as a block-local declaration -- making `$!`
            // propagate out of a block only if some EARLIER statement happened
            // to set it (`roast/integration/error-reporting.t`'s "Backtrace does
            // not change on additional .backtrace" was passing on exactly that
            // accident). Propagate it unconditionally instead.
            // The match state is the enclosing routine's in the same way: a
            // match in a block is seen after it, whatever ran before (#23498).
            if k.with_str(|s| s == "!")
                || (!in_saved && k.with_str(is_match_result_name) && !block_declared.contains(&k))
            {
                restored_env.insert_sym(k, v);
                continue;
            }
            // Package-qualified names (e.g. Test1::ns, Foo::Bar) are package-global
            // and must propagate out of any block scope where they were declared.
            // Sigils may appear before the qualifier (e.g. &Test1::ns, $Foo::var).
            // Skip internal Interpreter metadata keys (which contain `::` but are not
            // user-visible package names, e.g. `__mutsu_var_meta::x`).
            let is_package_qualified = crate::qualified::is_qualified(k)
                && !k.with_str(|s| {
                    s.trim_start_matches(['$', '@', '%', '&'])
                        .starts_with("__mutsu_")
                });
            if is_package_qualified {
                restored_env.insert_sym(k, v);
                continue;
            }
            // Package type objects declared inside a block (e.g.
            // `{ package Foo { ... } }`) must remain visible outside the
            // block as type objects, just like classes/roles. The
            // `RegisterPackage` opcode stores them in env under the bare
            // package name. Restrict this to keys that look like a real
            // package identifier (uppercase ASCII start, not internal/
            // special variables like `_` or `__mutsu_*`).
            // A `my subset` under the name of a type that stays visible (a
            // core or package type) is bound to its own storage name, and goes
            // with the block (#24157).
            if matches!(v.view(), ValueView::Package(target)
                if !(block_declared.contains(&k) && target.with_str(|t| t.contains('\u{0}'))))
                && !in_saved
                && k.with_str(|s| s.chars().next().is_some_and(|c| c.is_ascii_uppercase()))
                && !k.with_str(|s| lexical_class_names.iter().any(|n| n == s))
            {
                restored_env.insert_sym(k, v);
                continue;
            }
            // The mainline's `$_` has no entry until something sets it: a plain
            // block that is the first to assign it assigns that topic (#24469).
            if !in_saved
                && k == crate::symbol::wk::topic()
                && !binds_own_topic
                && !block_declared.contains(&k)
            {
                restored_env.insert_sym(k, v);
                continue;
            }
            if in_saved {
                // A block that BINDS its own topic (a `for`/`given`/`when`
                // body, a pointy `-> $_`) must not write that binding back to
                // the enclosing scope on exit. A plain nested block binds
                // nothing: inside `given $x { if COND { $_ = 'new' } ; say $_ }`
                // the `if` body's `$_` IS the enclosing topic, so an assignment
                // through it has to survive the block — skipping it wholesale
                // made the write invisible to the very next statement (while
                // still reaching `$x` through the topic's container, which is
                // what made the symptom so confusing). The same rule applies to
                // the `:=` alias metadata.
                if (k == crate::sym!("_") || k == crate::sym!("__mutsu_sigilless_alias::_"))
                    && binds_own_topic
                {
                    continue;
                }
                // Variables declared with `my` inside this block should not
                // propagate their values to the outer scope. Restore the outer
                // scope's original value instead. This also covers a
                // block-local `my $*x`/`my @*x`/`my %*x` redeclaration
                // (env-keyed `*x`/`@*x`/`%*x`) via the same `block_declared`
                // membership check -- but a plain reassignment of an
                // ALREADY-EXISTING dynamic var (`$*x = ...`, or a
                // `PROCESS::<$x> = ...` pseudo-stash write, which stores
                // through the identical `*x` env key) is NOT in
                // `block_declared` and correctly falls through to propagate,
                // matching real Raku: a dynamic-variable *write* mutates the
                // existing container and is visible after the block exits,
                // only a fresh `my $*x` redeclaration is block-scoped.
                //
                // A name-derived metadata key (`__mutsu_type::o`) is not itself in `block_declared`
                // — that set only records the bare variable name a `my`
                // declared, e.g. "o" — so a block-local typed `my Int $o`
                // shadowing an outer typed `my Str $o` would otherwise look
                // like an ordinary reassignment of an outer key and propagate
                // the block's own type constraint out (breaking the outer
                // `Str` enforcement after the block exits). Strip a known
                // metadata prefix and check the base name instead.
                // A `$*`-twigil dynamic var is recorded in `block_declared`
                // under its SIGILLESS spelling only (`exec_set_var_dynamic_op`
                // interns whatever name the compiler emits, which for a `my
                // $*x` redeclaration with no local slot is `*x`), while env
                // holds both `*x` and its sigilled mirror `$*x` in sync (see
                // `set_env_with_main_alias`). Checking `k` alone therefore
                // reverts `*x` but propagates `$*x` unchanged, leaking the
                // block-scoped redeclaration's value out under the sigilled
                // key (issue #8645, Case B: `$out = my $*OUT = Foo.new` left
                // `$*OUT` pointing at the block's `Foo` instance after exit,
                // even though `*OUT` was correctly restored). Check the
                // twigil alias of `k` too, so both spellings of one
                // redeclaration are treated identically.
                let owned_by_block_declared_name = block_declared.contains(&k)
                    || k.with_str(|s| {
                        // The declaration's type, `is default`, `is dynamic`
                        // and `will complain` records go with it (#22155).
                        s.strip_prefix("__mutsu_type::")
                            .or_else(|| s.strip_prefix(crate::meta_ns::MetaNs::VarDefault.prefix()))
                            .or_else(|| s.strip_prefix(crate::meta_ns::MetaNs::VarDynamic.prefix()))
                            .or_else(|| {
                                s.strip_prefix(crate::meta_ns::MetaNs::VarComplaint.prefix())
                            })
                            // A term's readonly marker (#25627).
                            .or_else(|| {
                                s.strip_prefix(crate::meta_ns::MetaNs::SigillessReadonly.prefix())
                            })
                            .is_some_and(|base| {
                                block_declared.contains(&crate::symbol::Symbol::intern(base))
                            })
                    })
                    || k.with_str(|s| {
                        crate::runtime::utils::twigil_dynamic_alias(s).is_some_and(|alias| {
                            block_declared.contains(&crate::symbol::Symbol::intern(&alias))
                        })
                    });
                if owned_by_block_declared_name {
                    continue;
                }
                restored_env.insert_sym(k, v);
            }
        }
        // Lexical-slot endgame slice 3: under shadow slots, a targeted reset
        // instead of restoring a whole-`locals` clone. `restored_env` already
        // holds the correct post-block value for every enclosing name — the
        // propagated inner value for a plain assignment-through, or the saved
        // outer value for names that must not propagate (`$_`, `$*dyn`,
        // block-declared `my`) — so re-seeding each such slot from it reproduces
        // exactly what the old whole-array restore + re-seed produced. The only
        // slots `restored_env` cannot cover are the block's own FRESH `my`
        // declarations (a name with no outer binding): those are absent from
        // `restored_env`, so Nil them here to stop the declaration leaking past
        // the block / into a later iteration (their unique shadow slot's
        // pre-block value is Nil by induction — see slice 1). A shadowing
        // declaration keeps a live untouched outer slot and a dead-post-block
        // inner slot, so it needs no reset.
        //
        // The `MUTSU_NO_SHADOW_SLOTS` opt-out has no distinct shadow slots, so it
        // still needs the whole-array restore.
        let protected_slots = code
            .block_scope_protected_slots
            .get(&((pre_start - 1) as u32))
            .map_or(&[][..], |p| &p[..]);
        if let Some(saved) = saved_locals {
            // MUTSU_NO_SHADOW_SLOTS opt-out: no distinct shadow slots. The (B)
            // per-store env-write suppresses the env mirror, so `restored_env`
            // (name-keyed, env-derived) holds a STALE value for any enclosing name
            // assigned inside the block — re-seeding a propagating slot from it
            // would clobber the live in-block value with the decl-time seed (the
            // `my $ct = CT.new(...)` -> `Any` clobber that broke a second `$ct.x`
            // inside one interpolation). Without distinct shadow slots the pre-block
            // LIVE value for every slot is available in the `saved` locals snapshot,
            // so this is slot-authoritative without depending on env: leave a
            // PROPAGATING enclosing slot at its live in-block value (every store
            // wrote the slot) and revert only NON-propagating slots to their
            // pre-block value — a shadowing decl shares the outer slot, so
            // `saved[idx]` IS the outer value; a fresh `my` slot's pre-block value
            // is Nil.
            for (idx, name) in code.locals.iter().enumerate() {
                // Dynamic-var slots (`*x`) are NOT blanket-reverted: like the
                // env-restore loop above, only a fresh `my $*x` redeclaration
                // (in `block_declared`) is block-scoped; a plain write-through
                // to an existing outer dynamic propagates.
                let non_propagating = name == "_"
                    || code
                        .local_sym(idx)
                        .is_some_and(|s| block_declared.contains(&s));
                if non_propagating && !state_slots.contains(&idx) {
                    self.locals[idx] = saved.get(idx).cloned().unwrap_or(Value::NIL);
                }
            }
        } else {
            // Shadow slots: slot-authoritative restore. A PROPAGATING enclosing
            // var already holds its live in-block value in its own slot (every
            // store writes the slot, `exec_set_local_op_inner`), so it needs no
            // env re-seed — this drops block exit's dependency on the per-store
            // env mirror for those slots (the §1.3 endgame's remaining coupling).
            // Only NON-propagating names must be reverted:
            //   - block-declared FRESH `my` (absent from `saved_env`, hence from
            //     `restored_env`): reset to Nil so the declaration cannot leak
            //     past the block / into a later iteration (its unique shadow
            //     slot's pre-block value is Nil by induction — slice 1).
            //   - block-declared SHADOWING names, the block topic `$_`, and
            //     `$*dyn` (present in `saved_env`): restore the saved outer value,
            //     which `restored_env` still holds because propagation was skipped
            //     for these names in the loop above.
            //
            // Only the slots of those names are visited — found through the
            // chunk's name index, not by scanning every local of the frame
            // (#9170).
            let topic_sym = crate::sym!("_");
            // Live enclosing bindings further out than the one each shadowed
            // name denotes after exit: the name-keyed `restored_env` value is
            // not theirs, so they keep their slot (#10856).
            let reset_syms = block_declared
                .iter()
                .copied()
                .chain((!block_declared.contains(&topic_sym)).then_some(topic_sym));
            for sym in reset_syms {
                // Dynamic-var slots are handled like the env-restore loop
                // above: only a genuine block-local `my $*x` (in
                // `block_declared`) reverts; a plain write-through propagates.
                let is_block_declared = block_declared.contains(&sym);
                for &idx in code.local_slots_of(sym) {
                    let idx = idx as usize;
                    if state_slots.contains(&idx) {
                        continue;
                    }
                    let name = &code.locals[idx];
                    if is_block_declared {
                        if owned_slots.contains(&idx) {
                            // A cell the enclosing env already bound on entry
                            // is the declaration's own binding, boxed before
                            // the block opened (a sub hoisted above the
                            // `BlockScope` captured it). The name-keyed env
                            // keeps that cell, so a Nil slot would later be
                            // synced back THROUGH it, wiping the value every
                            // other capture (a `whenever` callback) still
                            // reads. Leave the shared cell in place.
                            if let (ValueView::ContainerRef(slot_cell), Some(entry)) =
                                (self.locals[idx].view(), restored_env.get(name))
                                && let ValueView::ContainerRef(entry_cell) = entry.view()
                                && crate::gc::Gc::ptr_eq(&slot_cell, &entry_cell)
                            {
                                continue;
                            }
                            self.locals[idx] = Value::NIL;
                        } else if protected_slots.contains(&(sym, idx as u32)) {
                            continue;
                        } else {
                            if self.retain_inline_handler_slot_write(
                                &mut restored_env,
                                name,
                                idx,
                                inline_slot_write_gen_at_entry,
                            ) {
                                continue;
                            }
                            // An array that a closure keeps in the cell of its
                            // slot, which a declaration that stores by name (a
                            // constant) left there: env has no such cell
                            // (#25706).
                            if name.starts_with(['@', '%'])
                                && self.locals[idx].is_container_ref()
                                && !restored_env.get(name).is_some_and(Value::is_container_ref)
                            {
                                continue;
                            }
                            // The block-entry shadow prelude clears the formerly
                            // visible outer slot before initializing the fresh
                            // declaration slot. Restore that exact outer slot;
                            // never broadcast the value into the owned slot.
                            self.locals[idx] =
                                restored_env.get(name).cloned().unwrap_or(Value::NIL);
                        }
                    } else {
                        self.locals[idx] = restored_env.get(name).cloned().unwrap_or(Value::NIL);
                    }
                }
            }
        }
        // For `our`-scoped locals declared inside this block (or in the outer
        // scope but reassigned inside via `our $x = ...`), the persistent
        // package value in `our_vars` may have been updated. Refresh the
        // lexical alias from the package store so the outer scope sees the
        // new value (Raku semantics: `our` is an alias for a package var).
        for (slot, qualified) in &code.our_locals {
            let Some(local_name) = code.locals.get(*slot) else {
                continue;
            };
            // Two packages of the unit may each have an `our $x`, on one slot.
            if !self.our_link_owner_in_scope(qualified) {
                continue;
            }
            // Only refresh slots whose lexical alias existed in the outer
            // scope (i.e., the outer scope also declared `our $x`). For
            // `our` declarations made only inside the block, the lexical
            // alias is block-scoped and must not leak to the outer scope.
            let local_sym = crate::symbol::Symbol::intern(local_name);
            if !restored_env.contains_key_sym(local_sym) || fresh_keys.contains(&local_sym) {
                continue;
            }
            // A constant keeps its value. One of this block goes with it, and
            // one of another block (`{ constant $q = 5 }; { constant $q = 6 }`)
            // is not what the name means here: both leave the variable of the
            // enclosing scope that they hid. A declaration further down has not
            // come yet either.
            if code.is_constant_slot(*slot) || code.first_decl_ip(*slot).is_some_and(|ip| ip >= end)
            {
                continue;
            }
            // The name means an enclosing `my` after the block (#23622).
            if protected_slots.contains(&(local_sym, *slot as u32)) {
                continue;
            }
            if let Some(val) = self.get_our_var(qualified) {
                // A package variable held in a cell needs no refresh: an outer
                // `our` alias holds that very cell. An outer binding of the
                // name that holds anything else is another variable, a `my $x`
                // the block's `our $x` shadowed, and stays itself (#23620).
                if val.is_container_ref() {
                    continue;
                }
                if *slot < self.locals.len() {
                    self.locals[*slot] = val.clone();
                }
                // Around a `my` of the same name (`our $d; { my $d; { } }`)
                // the name goes on denoting that one: the slots of the blocks
                // still open hold a value, and a later slot is further in.
                let shadowed = code.local_slots_of(local_sym).iter().any(|&idx| {
                    let idx = idx as usize;
                    idx > *slot && self.locals.get(idx).is_some_and(|held| !held.is_nil())
                });
                if !shadowed {
                    restored_env.insert(local_name.clone(), val);
                }
            }
        }
        *self.env_mut() = restored_env;
        self.sync_block_exit_alias_targets(code, end, owned_slots);
        // Drop readonly flags for block-declared variables so a later outer
        // `my` redeclaration of the same name is not marked as readonly by
        // the now-gone binding (`my %h := SetHash.new(...)` inside a block
        // must not leave `%h` readonly in the outer scope).
        // A name the outer scope had readonly before is readonly again.
        for sym in &block_declared {
            self.lexicals.unmark_readonly_sym(*sym);
        }
        self.restore_prior_marks(code, &prior_marks, !suspended, |_, slot| {
            !owned_slots.contains(&(slot as usize))
        });
        if let Some(kind) = topic_mark {
            self.lexicals.restore_topic_readonly(kind);
        }
        // Note: `our`-scoped variables persist in our_vars and are accessible
        // via package-qualified names (e.g., $Pkg::var) after block exit.
        self.types.pop_enum_scope();
        self.types.pop_lexical_class_scope();
        self.pop_block_scope_depth();
        self.control.pop_once_scope();
        self.enter_result_stack.truncate(enter_result_base);
        // Drop this block's callframe (and any leaked nested bare-block frames)
        // on every exit path. Runs regardless of body success/failure because the
        // body result is carried as a value (`body_result`) and only `?`-ed at the
        // very end, so this restore is exception-safe.
        self.truncate_routine_stack(routine_base);

        if let Err(e) = post_res {
            // POST failure overrides successful body and return-value body exits
            if body_result.is_ok() && queue_res.is_ok() {
                return Err(e);
            }
            // POST failure also overrides a "return" (non-exceptional exit)
            if let Err(ref be) = body_result
                && be.return_value.is_some()
            {
                return Err(e);
            }
        }
        if let Err(e) = queue_res {
            if body_result.is_ok() {
                return Err(e);
            }
            if let Err(ref be) = body_result
                && self.phaser_error_replaces(&e, be, kind.routine_body)
            {
                return Err(e);
            }
            // Return prioritization (S06-advanced/return-prioritization.t):
            // when both the body and the LEAVE queue exited via `return`, a
            // return raised *inside* a LEAVE phaser overrides an in-flight
            // return that targets this same routine (`LEAVE return 1; return
            // 0` returns 1), and a closure called in LEAVE may redirect the
            // unwind to an outer routine. But an in-flight return already
            // unwinding to an *outer* routine is not interruptible by a
            // LEAVE-side return aimed at this frame (tests 6/7).
            if e.is_return()
                && let Err(ref be) = body_result
                && be.is_return()
            {
                // Asked of the frame, not of the env: a light call leaves the
                // caller's callable id in the env.
                // Inside a nested block the return under way is the one
                // the routine gets.
                let same_target = be.return_target() == e.return_target();
                if (kind.routine_body || !same_target)
                    && (same_target || !self.return_passes_through_innermost_routine(be))
                {
                    return Err(e);
                }
            }
        }
        if let Err(e) = body_result {
            return Err(match suspension {
                Some(suspension) => {
                    let saves = self.suspend_let_saves(let_mark);
                    let e =
                        self.suspend_block(code, *ip, queue_start, e, suspension, &block_declared);
                    self.keep_region_saves(code, *ip, saves);
                    e
                }
                None => e,
            });
        }
        *ip = end;
        Ok(())
    }

    /// Whether what a `LEAVE`, `KEEP` or `UNDO` phaser threw, `thrown`, goes on
    /// in place of `exit`, the way the block was being left. An exception
    /// ends a `return` or a `next` on its way out, and so does a `next` a
    /// `return`. An exception of the block itself is over once a handler around
    /// it took it; one that nobody takes ends the program before the block is
    /// left (#26116). A `fail` or a `return` of the phaser leaves for the
    /// routine, which a nested block on its way out is doing already: it counts
    /// in the block of the routine itself and over an exception.
    // Cost: O(1).
    fn phaser_error_replaces(
        &self,
        thrown: &RuntimeError,
        exit: &RuntimeError,
        routine_body: bool,
    ) -> bool {
        use crate::vm::vm_misc_block::is_exceptional_block_exit;
        let handled = || match exit.catch_inline_verdict() {
            Some((_, verdict)) => verdict == crate::value::CatchInlineVerdict::Handled,
            None => !self.control.catch_handlers.is_empty(),
        };
        let exit_is_exception = is_exceptional_block_exit(exit) && !exit.is_fail();
        if thrown.is_fail() {
            return if exit_is_exception {
                handled()
            } else {
                routine_body
            };
        }
        if thrown.is_return() {
            return if exit.is_fail() {
                routine_body
            } else {
                exit_is_exception && handled()
            };
        }
        if !is_exceptional_block_exit(thrown) {
            // A `leave` says `last` too, and ends the phaser alone.
            return exit.is_return() && (thrown.is_next() || thrown.is_last()) && !thrown.is_leave;
        }
        !is_exceptional_block_exit(exit) || handled()
    }
}

/// A `state @s`/`%s` declaration names its fresh container, as `my`
/// does (`@s.VAR.name` is "@s" through any later pass-by-binding chain).
/// The caller detached the container, so stamping touches no other holder.
// Cost: O(1).
fn named_state_container(name: &str, mut container: Value) -> Value {
    if !crate::runtime::utils::has_anon_marker(name) {
        container.stamp_descriptor_name(name);
    }
    container
}

/// A `state` slot's interned name, which its readonly unmark is keyed by.
// Cost: O(1).
#[inline]
pub(super) fn state_slot_name_sym(code: &CompiledCode, slot: usize) -> crate::symbol::Symbol {
    code.locals_syms()
        .get(slot)
        .copied()
        .unwrap_or_else(|| crate::symbol::Symbol::intern(&code.locals[slot]))
}
