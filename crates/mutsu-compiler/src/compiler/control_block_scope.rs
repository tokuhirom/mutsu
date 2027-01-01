//! The statement-position bare-block scope emitter.
//!
//! Split out of the `Stmt::Block` arm of `Compiler::compile_stmt` when the two
//! bare-block lowerings were unified (see `control_block.rs`): this is the
//! `OpCode::BlockScope` half of `BlockShape::Plain`, and it is long enough
//! (block-entry shadow resets, `sub` hoisting, typed-declaration hoisting) to
//! deserve its own file.

use super::*;
use crate::compiler::control_block::LetFrame;

impl Compiler {
    /// Emit `OpCode::BlockScope` around `stmts` compiled as statements.
    ///
    /// `is_bare` distinguishes a genuine source `{ ... }` (a Raku callframe)
    /// from a synthesized `if`/`while`/`loop` body re-wrapped in `Stmt::Block`.
    ///
    /// `let_frame` asks for an `OpCode::LetBlock` *inside* this scope, around
    /// the body statements: a `let`/`temp` block is an ordinary block that also
    /// owns a save frame, not a different kind of block (GH-7645). See
    /// [`Compiler::emit_body_let_frame`] for why the frame nests inside rather
    /// than outside.
    pub(super) fn emit_statement_block_scope(
        &mut self,
        stmts: &[Stmt],
        is_bare: bool,
        let_frame: Option<LetFrame>,
    ) {
        // Plain blocks still create a lexical routine scope.
        // `BlockScope` snapshots env before the body and restores
        // it after (dropping any new env key), so a `my TYPE $x`
        // compiled while this flag is set can safely use the
        // env-only SetVarTypeScoped opcode — see
        // `lexically_in_block`'s doc comment.
        let saved_lexically_in_block = std::mem::replace(&mut self.lexically_in_block, true);
        let idx = self.code.emit(OpCode::BlockScope {
            pre_end: 0,
            enter_end: 0,
            body_end: 0,
            keep_start: 0,
            undo_start: 0,
            post_start: 0,
            end: 0,
            is_bare_block: is_bare,
            decont_result: false,
            routine_body: false,
            asks_result: false,
        });
        self.code.patch_block_pre_end(idx);
        self.code.patch_block_enter_end(idx);
        // Raku's `my` declarations are visible for the entire
        // enclosing block, even though the value is only
        // (re-)initialized when execution reaches the declaration
        // statement. mutsu's per-routine local-slot storage
        // (`alloc_local` reuses the slot for a same-named
        // declaration) means a block's own `my $x` only shadows a
        // same-named outer local once its VarDecl statement
        // actually runs — so a hoisted nested `sub` invoked (via
        // forward reference) before that point would wrongly
        // observe the OUTER value instead of an undefined one.
        // Reset such shadowing slots to Nil right at block entry,
        // before hoisting nested subs, so the shadow is visible
        // from the very start of the block (roast
        // S04-declarations/my-6e.t: "declared below the calling
        // position"). Scoped narrowly to blocks that actually
        // declare a nested `sub` (the only way to observe the
        // early value) and to plain `$`-sigil scalars, to avoid
        // clobbering a lingering type constraint that a sibling
        // block left on a reused `@`/`%` slot (e.g. `my Int @a`
        // followed later by an untyped `my @a` sharing the slot —
        // an unconditional Nil reset there would fail the typed
        // slot's type check; a real initializer's value normally
        // satisfies it, so only the premature reset is unsafe).
        if stmts.iter().any(|s| matches!(s, Stmt::SubDecl { .. })) {
            for s in stmts.iter() {
                if let Stmt::VarDecl {
                    name,
                    is_state: false,
                    is_our: false,
                    constant,
                    ..
                } = s
                    // Plain lexical scalars store a bare, sigil-stripped
                    // name (`my $x` -> "x"); `@`/`%`/`&` sigils and
                    // twigils (`.`/`!`/`*`) keep their marker prefix.
                    && !name.starts_with('@')
                    && !name.starts_with('%')
                    && !name.starts_with('&')
                    && !name.starts_with('.')
                    && !name.starts_with('!')
                    && !name.starts_with('*')
                    && !name.contains("::")
                    && let Some(&slot) = self.local_map.get(name.as_str())
                    && !constant.is_some()
                    // A name an enclosing, still-active scope declared maps to
                    // THAT scope's slot: the block's own `my` gets a fresh one
                    // when it is compiled (`declare_local`), so resetting this
                    // slot would clobber the outer variable, or die storing
                    // through its readonly binding (`my $a := 1; { sub f {};
                    // my $a = 5 }`).
                    && !(shadow_slots_active()
                        && self.local_scopes.iter().any(|f| f.contains_key(name.as_str())))
                {
                    // Stored as a declaration (`my $x;`), not an assignment:
                    // a readonly container a sibling scope's same-named
                    // binding left there (`my $c := "lit"` in an earlier
                    // block) is replaced rather than written through, while a
                    // hoisted routine of the block still shares the slot's
                    // cell (a raw store detached it: roast
                    // S02-names-vars/variables-and-packages.t).
                    self.code.emit(OpCode::LoadNil);
                    self.code.emit(OpCode::SetLocalDecl {
                        slot,
                        explicit_init: false,
                        typechecked: false,
                    });
                }
            }
        }
        // Hoist sub declarations: register subs first so forward
        // references like `&fa` work before the sub is textually
        // declared (Raku sub hoisting semantics).
        // Strip non-internal custom traits during hoisting — types/roles
        // may not be registered yet; traits are applied during the normal pass.
        // Plan-only, like every other hoist site: the source-order compile
        // hands the plan its bodies and the free-variable slot bakes, which
        // only that textual position can resolve (#9911).
        // A block's own `my constant Int = Str` rebinds the type name for
        // the whole block, so the hoisted sub plans below must already
        // resolve it (#21605). Restored at block exit.
        let saved_type_aliases = self.type_aliases.clone();
        for (name, target) in super::body_scans::type_aliases(stmts) {
            self.type_aliases.insert(name, target);
        }
        // ADR-20766: a mainline block's own routines may be frame lexicals.
        self.begin_block_lexical_routines(stmts);
        self.note_lexsubs_of_escaping_subs(stmts);
        // A `proto` first: registering it clears its family (#20907).
        self.hoist_protos(stmts, true);
        self.hoist_subs_in_order(stmts, true);
        // Raku's `my TYPE $x` is in effect for the WHOLE block, not
        // just from its textual position, so an earlier statement
        // that reaches the name (an `EVAL '$x = ...'`, a nested sub
        // called before the declaration) must already see the
        // constraint. The value-position/inline block path does this
        // in `compile_block_inline`; this statement-position
        // `BlockScope` path did not, so the very same block silently
        // lost its declared types just because a statement followed
        // it (`t/typed-decl-hoist-block-forms.t`).
        self.hoist_typed_var_decls(stmts);
        // A statically named `require` declares its placeholder at block entry.
        self.hoist_require_stubs(stmts);
        self.emit_body_let_frame(stmts, let_frame);
        self.record_block_scope_protected_slots(idx);
        self.code.patch_block_body_end(idx);
        self.code.patch_block_keep_start(idx);
        self.code.patch_block_undo_start(idx);
        self.code.patch_block_post_start(idx);
        self.code.patch_loop_end(idx);
        self.lexically_in_block = saved_lexically_in_block;
        self.type_aliases = saved_type_aliases;
    }

    /// Record, for the `BlockScope` at op index `idx`, the enclosing slots its
    /// exit must not re-seed (see `CompiledCode::block_scope_protected_slots`).
    ///
    /// The innermost local-scope frame is this block's own. For each name it
    /// shadows, the frame's `prev` is the slot the name denotes after the
    /// block exits, the one slot the exit restores; a name it does not declare
    /// denotes then what it denotes now. Every ancestor frame that itself
    /// shadowed the name recorded the slot visible before *it*; those are live
    /// bindings further out, which the name-keyed exit value does not
    /// describe.
    // Cost: O(n), n = names the enclosing scopes declare.
    pub(super) fn record_block_scope_protected_slots(&mut self, idx: usize) {
        if !shadow_slots_active() {
            return;
        }
        let Some((own, ancestors)) = self.local_scopes.split_last() else {
            return;
        };
        let mut protected = self.our_slots_over_enclosing_my();
        // Every name an enclosing scope shadows, whether this block declares it
        // itself or only a loop body inside it does: the exit sees both.
        for frame in ancestors {
            for (name, further_out) in frame.iter() {
                let Some(slot) = *further_out else {
                    continue;
                };
                let visible = match own.get(name) {
                    Some(prev) => *prev,
                    None => self.local_map.get(name).copied(),
                };
                if slot != u32::MAX && visible.is_some_and(|v| v != u32::MAX && v != slot) {
                    protected.push((crate::symbol::Symbol::intern(name), slot));
                }
            }
        }
        if !protected.is_empty() {
            self.code
                .block_scope_protected_slots
                .insert(idx as u32, protected.into_boxed_slice());
        }
    }

    /// Compile `stmts` as the body of a statement-position block, optionally
    /// bracketed by the `let`/`temp` save frame `let_frame` describes.
    ///
    /// The frame nests INSIDE `OpCode::BlockScope` rather than wrapping it,
    /// because `exec_let_block_op` decides success from the block's own value
    /// and the statement form delivers that value through the topic
    /// (`compile_last_stmt_as_topic`). `BlockScope`'s exit deliberately does not
    /// write a block-bound topic back to the enclosing scope, so a frame placed
    /// outside would read the *enclosing* topic instead of the block's value.
    pub(super) fn emit_body_let_frame(&mut self, stmts: &[Stmt], let_frame: Option<LetFrame>) {
        let unsunk = self.stmt_unsunk;
        let written_last = super::sunk_tail::written_last(stmts);
        let Some(frame) = let_frame else {
            for (i, s) in stmts.iter().enumerate() {
                self.compile_stmt_of_dropped_block(s, unsunk, Some(i) == written_last);
            }
            return;
        };
        let idx = self.code.emit(OpCode::LetBlock {
            body_end: 0,
            value_on_stack: false,
        });
        for (i, s) in stmts.iter().enumerate() {
            if i == stmts.len() - 1 && frame.needs_value {
                // A real `let` rolls its saves back unless the block succeeded,
                // so route the last statement's value through the topic for
                // `exec_let_block_op` to test.
                self.compile_last_stmt_as_topic(s);
            } else {
                self.compile_stmt_of_dropped_block(s, unsunk, Some(i) == written_last);
            }
        }
        self.code.patch_let_block_end(idx);
    }
}
