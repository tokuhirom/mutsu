//! Scope ops: `whenever` scope execution.
use super::*;

impl Interpreter {
    /// Promote the `supply` block's own `my` lexicals to shared container cells
    /// so every callback the block registers reads and writes ONE binding.
    ///
    /// A `whenever`/`LAST`/`QUIT` callback captures the live env by value, and
    /// each callback then persists its own writes against its own `Sub` id. That
    /// makes the block's lexical a per-callback snapshot: a sibling `whenever`
    /// never saw the first one's writes, and a `LAST` phaser read the value the
    /// variable had when the block started — `supply { my $acc = ''; whenever $s
    /// { $acc ~= $_; LAST emit $acc } }` emitted the empty string, which is how
    /// Cro's `application/x-www-form-urlencoded` body parser decoded every
    /// request body as empty. A cell is captured by reference and overwrites a
    /// same-named caller lexical on entry (see the `ContainerRef` arm of the
    /// closure-env merge in `resolution_call_sub.rs`), so it fixes the sharing
    /// without giving up the lexical-scoping vouch `owned_lexicals` provides.
    ///
    /// Only names the block itself declared with `my` are promoted. The emitter
    /// parameter is not (it is dispatched on as an object), and neither are
    /// captured outer lexicals — those belong to the declaring frame.
    fn share_supply_block_lexicals(&mut self, code: &CompiledCode) {
        for sym in &code.my_declared_sym {
            if code.free_var_syms.contains(sym)
                || code.supply_emitter_sym == Some(*sym)
                // A `my enum`'s type and variant names are `my`-declared too,
                // but they are not variables: they must keep resolving to the
                // enum binding, and a cell in their slot hides it
                // (t/supply-block-enum-lexical.t).
                || code.my_declared_enum_sym.contains(sym)
            {
                continue;
            }
            let Some(current) = self.env().get_sym(*sym).cloned() else {
                continue;
            };
            if matches!(current.view(), ValueView::ContainerRef(_)) {
                continue;
            }
            let cell = current.into_container_ref();
            // The body's own slot holds the cell the environment does
            // (ADR-0097 §15).
            if let Some(slot) = sym.with_str(|name| self.slot_of_written_name(code, name)) {
                self.locals[slot] = cell.clone();
            }
            self.env_mut().insert_sym(*sym, cell);
        }
    }

    pub(super) fn exec_whenever_scope_op(
        &mut self,
        code: &CompiledCode,
        body_idx: u32,
        body_cc_idx: u32,
        phasers: &[crate::opcode::WheneverPhaser],
        yields_value: bool,
    ) -> Result<(), RuntimeError> {
        let supply_val = self.stack.pop().unwrap_or(Value::NIL);
        // Lexicals the enclosing `supply { … }` body declared with `my`. The
        // `whenever` callbacks built below capture the live env and are
        // dispatched later from the emitting thread, whose ambient env is
        // the main script's — these names must resolve to the block's own
        // binding, not to a caller lexical that happens to share the name.
        // A name that is also a free var of this frame refers to the OUTER
        // binding for its pre-declaration uses, so it is not owned here.
        //
        // Restricted to the body of a `supply` or `react` block on purpose:
        // any other frame's `my_declared_sym` is more than the block's. See
        // `CompiledCode::is_supply_block_body`.
        //
        // A `whenever` registered from inside ANOTHER `whenever`'s body runs
        // in that callback's compiled closure, which is not the supply body
        // and so computes nothing below. The enclosing callback's own owned
        // set is its `authoritative_captures`, which reach this frame's
        // `frame_authoritative` and through it every closure built here
        // (`compute_authoritative_captures`).
        let mut owned_lexicals: Vec<crate::symbol::Symbol> = Vec::new();
        if code.is_supply_block_body {
            let mut owned: Vec<crate::symbol::Symbol> = code
                .my_declared_sym
                .iter()
                .filter(|sym| !code.free_var_syms.contains(sym))
                .copied()
                .collect();
            // The block's own emitter is its PARAMETER, not a `my`, so the
            // filter above never sees it — yet it is the one name that MUST
            // resolve to this instance. The generated name is unique per
            // parse site but shared by every runtime instance of that site,
            // so a supply chain built by calling the same routine twice
            // (`$s = xform($s); $s = xform($s)`, exactly what Cro's
            // middleware pipeline does) has two live instances of one block:
            // tapping the outer one runs the inner one's body, whose binding
            // then answered the OUTER body's `emit`, feeding the outer supply
            // its own output forever.
            if let Some(sym) = code.supply_emitter_sym
                && !owned.contains(&sym)
            {
                owned.push(sym);
            }
            // The body's never-written free variables are owned too. A supply
            // block body is a scope its caller never re-enters, and its
            // `whenever` callbacks are dispatched much later from an arbitrary
            // frame — so a lexical it captured must not be re-resolved against
            // whoever happens to dispatch it. Two live instances of one parse
            // site make this concrete: with
            // `Cro::HTTP::Router::RouteSet.transformer`'s
            // `supply { whenever $requests { … } }` instantiated for both the
            // outer route set and a delegated inner one, the inner body's
            // callback saw the OUTER `$requests`.
            //
            // Only `authoritative_free_vars` qualify — the captures the
            // *creating frame* vouched for as never written after the capture.
            // A capture the supply body writes is shared state whose updates
            // must reach the declaring frame (`whenever $s.on-close({ $closed
            // = True })`), and one the declaring frame reassigns after the
            // block was built must still be read live (`my $gate = 0; my $sup
            // = supply { … emit $gate … }; $gate = 9`) — freezing either here
            // would be a by-value snapshot that silently goes stale.
            for sym in &code.authoritative_free_vars {
                if !owned.contains(sym) {
                    owned.push(*sym);
                }
            }
            // An enum key's bare spelling lives in its own env namespace
            // (`enum_bare_key`), so the vouch has to name that key too, or a
            // same-named key of an enum the dispatching scope sees (TAP's
            // `supply { enum Mode <Normal …> }` against the file's
            // `enum Formatter::Volume (:Normal(0))`) wins in the callback.
            // Inside a package the bareword probe consults the package's
            // own `Pkg::v` entry first, which the block's registration
            // rebound as well, so that key is vouched for the same way.
            let pkg = self.current_package_sym();
            for sym in &code.my_declared_enum_sym {
                let bare = sym.with_str(|s| {
                    crate::symbol::Symbol::intern(&crate::runtime::enum_bare_names::enum_bare_key(
                        s,
                    ))
                });
                let in_pkg = (!self.current_package_is_global())
                    .then(|| crate::qualified::qualified(pkg, *sym));
                for key in std::iter::once(bare).chain(in_pkg) {
                    if !owned.contains(&key) {
                        owned.push(key);
                    }
                }
            }
            owned_lexicals = owned;
            self.share_supply_block_lexicals(code);
        }
        // The body and its phasers are closures compiled at this site, built
        // after the supply block's lexicals were shared so their captures see
        // the shared cells. Captured-and-mutated lexicals are boxed by the
        // build itself (`box_captured_lexicals`): the callbacks are dispatched
        // later, possibly cross-thread, so a by-value copy would miss the
        // parent frame's later writes.
        let callback = self.build_whenever_closure(code, body_idx, body_cc_idx, &owned_lexicals);
        let mut last_callbacks = Vec::new();
        let mut quit_callbacks = Vec::new();
        for phaser in phasers {
            let cb =
                self.build_whenever_closure(code, phaser.body_idx, phaser.cc_idx, &owned_lexicals);
            if phaser.is_quit {
                quit_callbacks.push(cb);
            } else {
                last_callbacks.push(cb);
            }
        }
        let tap = loan_env!(
            self,
            run_whenever_with_value(
                supply_val,
                yields_value,
                callback,
                last_callbacks,
                quit_callbacks
            )
        )?;
        if yields_value {
            self.stack.push(tap);
        }
        Ok(())
    }

    /// Build one `whenever` callback (the body, or a `LAST`/`QUIT` phaser)
    /// from its compiled closure. `owned` names the lexicals the enclosing
    /// supply block owns: they join the closure's authoritative captures, so
    /// the frame that later dispatches it cannot shadow them.
    fn build_whenever_closure(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        cc_idx: u32,
        owned: &[crate::symbol::Symbol],
    ) -> Value {
        let spec = crate::vm::vm_closure_build::ClosureSpec {
            routine_cell: None,
            name: crate::symbol::well_known::anon(),
            signature: code.closure_signature(idx as usize),
            // A body without a signature takes the emitted value as its topic,
            // as a bare block does.
            empty_sig: false,
            is_rw: false,
            is_raw: false,
            is_bare_block: true,
            return_type: None,
            callable_type: None,
            capture_match_var: false,
            freeze_readonly_captures: false,
        };
        let val = self.build_closure(code, idx, Some(cc_idx), spec);
        let extra: Vec<crate::symbol::Symbol> = match val.as_sub() {
            Some(data) => owned
                .iter()
                .filter(|sym| !data.authoritative_captures.contains(sym))
                .copied()
                .collect(),
            None => Vec::new(),
        };
        if extra.is_empty() {
            return val;
        }
        let mut data = val.as_sub().expect("built closure is a Sub").clone();
        data.authoritative_captures.extend(extra);
        Value::from_sub_data(data)
    }
}

impl crate::runtime::type_state::TypeState {
    /// Walk the MRO of `class_name` to find a parameterized Array or Hash parent.
    /// Returns the element type if found (e.g. "Str" for `Array[Str]`).
    pub(super) fn find_parameterized_container_parent(&self, class_name: &str) -> Option<String> {
        let parents = self.class_parents_readonly(class_name);
        for parent in &parents {
            if let Some(inner) = parent
                .strip_prefix("Array[")
                .or_else(|| parent.strip_prefix("List["))
                .and_then(|s| s.strip_suffix(']'))
            {
                return Some(inner.trim().to_string());
            }
        }
        // Also check the class itself in case it IS a parameterized type
        if let Some(inner) = class_name
            .strip_prefix("Array[")
            .or_else(|| class_name.strip_prefix("List["))
            .and_then(|s| s.strip_suffix(']'))
        {
            return Some(inner.trim().to_string());
        }
        None
    }
}
