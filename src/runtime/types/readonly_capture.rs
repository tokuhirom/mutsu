//! A code object's own view of the readonly state of the variables it captures.
//!
//! `Interpreter::readonly_vars` is keyed by bare name and follows the *dynamic*
//! call stack: every routine marks its non-`is rw` scalar parameters on entry and
//! the journal (`enter_readonly_frame`) unmarks them on exit. That is exactly
//! right for a frame's OWN variables, but a variable a closure (or a `my sub`
//! code object) captures belongs to the frame that CREATED it, not to whoever
//! calls it later. A caller's readonly parameter `$string` therefore made the
//! assignment to the callee's own captured `my $string` fail (#10389):
//!
//! ```raku
//! sub mk() { my $string; my sub start() { $string = 1 }; &start }
//! sub cc($string) { my $s = mk(); $s() }   # "Cannot assign to a readonly variable"
//! ```
//!
//! The registry cannot say which binding a mark belongs to, so the code object
//! records it instead. Creation ([`crate::runtime::lexical_state::LexicalState::capture_readonly_state`]) notes
//! which of the scalar variables the body writes were readonly in the creating
//! frame, and entry ([`crate::runtime::lexical_state::LexicalState::reconcile_captured_readonly`]) puts the
//! registry back in that state for the duration of the call -- journaled, so the
//! caller's own marks return when the call does. For a write only the *written*
//! free variables matter. The registry also says that a variable names a value
//! with no container, which a read asks about (`.VAR`, `=:=`, a bind), so those
//! marks are recorded for the variables the body reads
//! ([`crate::value::ReadonlySnapshot::bound_reads`]).
//!
//! A class or role **method** has the same problem with no code object to
//! carry the record (#11054): `my $v; class FH { method m($t) { $v = $t } }`
//! called from `sub caller($v) { FH.m($v) }` saw the caller's readonly `$v`.
//! Its compiled body may not exist yet when the declaration registers, so the
//! declaring frame's marks are snapshotted whole
//! ([`crate::runtime::lexical_state::LexicalState::capture_declaring_readonly_state`]) onto the `MethodDef`,
//! and method entry narrows the snapshot to the variables the body writes. A
//! top-level routine's code value (`my $s = &setter; $s($v)`, #11070) takes the
//! same declaration-time snapshot from its `FunctionDef`: its free variables
//! belong to no running routine frame, so the frame that mentions `&setter`
//! says nothing about them.
//!
//! Both kinds of record go through one reconcile
//! ([`crate::runtime::lexical_state::LexicalState::reconcile_captured_readonly`]); a declaration-time snapshot
//! differs only in which absent marks it clears (see
//! [`crate::value::ReadonlySnapshot::at_declaration`]).

use super::*;
use crate::ast::ReadonlyKind;
use crate::opcode::CompiledCode;
use crate::value::{CapturedReadonly, ReadonlySnapshot};
use std::sync::{Arc, LazyLock};

/// Shared by every creation-time record whose frame had nothing readonly, so
/// the common case allocates nothing.
static NO_READONLY_CAPTURES: LazyLock<CapturedReadonly> =
    LazyLock::new(|| snapshot(Vec::new(), false));

/// The declaration-time counterpart of [`NO_READONLY_CAPTURES`].
static NO_READONLY_AT_DECLARATION: LazyLock<CapturedReadonly> =
    LazyLock::new(|| snapshot(Vec::new(), true));

fn snapshot(marks: Vec<(Symbol, ReadonlyKind)>, at_declaration: bool) -> CapturedReadonly {
    snapshot_with_topic(marks, at_declaration, None, Vec::new())
}

fn snapshot_with_topic(
    marks: Vec<(Symbol, ReadonlyKind)>,
    at_declaration: bool,
    topic: Option<Option<ReadonlyKind>>,
    bound_reads: Vec<(Symbol, ReadonlyKind)>,
) -> CapturedReadonly {
    Arc::new(ReadonlySnapshot {
        marks: marks.into_boxed_slice(),
        at_declaration,
        topic,
        bound_reads: bound_reads.into_boxed_slice(),
    })
}

/// A record holding only the creation scope's topic mark. Shared per mark,
/// so creating a block that merely reads `$_` allocates nothing.
// Cost: O(1).
fn topic_only_snapshot(topic: Option<ReadonlyKind>) -> CapturedReadonly {
    static RECORDS: LazyLock<[CapturedReadonly; 6]> = LazyLock::new(|| {
        [
            None,
            Some(ReadonlyKind::Alias),
            Some(ReadonlyKind::Immutable),
            Some(ReadonlyKind::ImmutableValue),
            Some(ReadonlyKind::ImmutableDeep),
            Some(ReadonlyKind::TypeObject),
        ]
        .map(|kind| snapshot_with_topic(Vec::new(), false, Some(kind), Vec::new()))
    });
    let index = match topic {
        None => 0,
        Some(ReadonlyKind::Alias) => 1,
        Some(ReadonlyKind::Immutable) => 2,
        Some(ReadonlyKind::ImmutableValue) => 3,
        Some(ReadonlyKind::ImmutableDeep) => 4,
        Some(ReadonlyKind::TypeObject) => 5,
    };
    Arc::clone(&RECORDS[index])
}

/// Is `sym` a variable whose readonly state is decided by the bare-name
/// registry and is not one of the names the call machinery manages itself?
///
/// That is a plain user scalar: `$x`, stored sigil-less as `x`. The topic `_`,
/// dynamics (`*x`), specials (`/`, `!`, `?x`, digits) and `__mutsu_*` metadata
/// all start with something other than a letter and are excluded; a sigiled
/// name (`@a`) is never a registry key, so probing one is a harmless no-op.
fn is_reconcilable(sym: Symbol) -> bool {
    sym.is_plain_user_lexical()
        || sym.with_str(|s| {
            s.starts_with(|c: char| c.is_ascii_uppercase())
                && s.chars()
                    .all(|c| c.is_alphanumeric() || c == '_' || c == '-')
        })
}

/// Whether `code` (or a closure nested in it) writes a free variable, or hands
/// one on as a container ([`written_free_vars`]).
// Cost: O(1).
fn writes_free_vars(code: &CompiledCode) -> bool {
    !(code.free_var_writes.is_empty()
        && code.free_var_container_writes.is_empty()
        && code.nested_sub_written_free.is_empty()
        && code.container_ref_capture_syms.is_empty()
        && code.free_var_call_arg_syms.is_empty())
}

/// The free variables `code` (or a closure nested in it) writes, or hands on as
/// containers: to a bind, or to a parameter that may write them.
fn written_free_vars(code: &CompiledCode) -> impl Iterator<Item = Symbol> + '_ {
    code.free_var_writes
        .iter()
        .chain(code.free_var_container_writes.iter())
        .chain(code.nested_sub_written_free.iter())
        .chain(code.container_ref_capture_syms.iter())
        // `{ f($n) }` with `sub f($p is rw)` (#25885).
        .chain(code.free_var_call_arg_syms.iter())
        .copied()
        .filter(|sym| is_reconcilable(*sym))
}

impl crate::runtime::lexical_state::LexicalState {
    /// Whether the last change to the mark of `sym` was made before the
    /// innermost readonly frame was entered.
    // Cost: O(j), j = journal entries since that change.
    pub(crate) fn marked_by_a_caller(&self, sym: Symbol) -> bool {
        use crate::runtime::ReadonlyUndo;
        let mut entered = false;
        for entry in self.readonly_undo.borrow().iter().rev() {
            match entry {
                ReadonlyUndo::Scope => entered = true,
                ReadonlyUndo::Marked(changed)
                | ReadonlyUndo::Unmarked(changed, _)
                | ReadonlyUndo::Rekinded(changed, _) => {
                    if *changed == sym {
                        return entered;
                    }
                }
            }
        }
        false
    }

    /// Whether `sym`, marked readonly now, had no mark before the routines now
    /// running were entered: the oldest change the journal holds for it says
    /// what it was.
    // Cost: O(j), j = journal entries of the running frames.
    pub(crate) fn unmarked_outside_routines(&self, sym: Symbol) -> bool {
        use crate::runtime::ReadonlyUndo;
        self.readonly_undo
            .borrow()
            .iter()
            .find_map(|entry| match entry {
                ReadonlyUndo::Marked(marked) => (*marked == sym).then_some(true),
                ReadonlyUndo::Unmarked(marked, _) | ReadonlyUndo::Rekinded(marked, _) => {
                    (*marked == sym).then_some(false)
                }
                ReadonlyUndo::Scope => None,
            })
            .unwrap_or(false)
    }

    /// Record, for a code object being created from `code` right now, which of
    /// the variables it writes are readonly in the creating frame. `None` when
    /// the code writes no free variable and reads none bound straight to a
    /// value, so there is nothing to reconcile later.
    // Cost: O(v), v = scalar free variables of `code`; O(1) when nothing is readonly.
    pub(crate) fn capture_readonly_state(&self, code: &CompiledCode) -> Option<CapturedReadonly> {
        // A block that writes `$_` and is called with no argument writes the
        // topic of the scope it was created in (#19067). One that only reads
        // it, and has no `$_` of its own, sees that topic too: handing it to
        // an `is rw` parameter, or asking for its `.VAR`, must find the loop
        // topic as readonly as it is there, whoever runs the block (a routine
        // with its own `$_` in between unmarks the name, #21216).
        let topic_sym = crate::symbol::wk::topic();
        let topic_is_outer = !code.is_routine
            && (code.writes_topic || (code.reads_topic && !code.locals_sym.contains(&topic_sym)));
        let topic = topic_is_outer.then(|| self.readonly_kind_sym(topic_sym));
        let bound_reads = self.containerless_reads(code);
        if !writes_free_vars(code) {
            if !bound_reads.is_empty() {
                return Some(snapshot_with_topic(Vec::new(), false, topic, bound_reads));
            }
            return topic.map(topic_only_snapshot);
        }
        if self.no_readonly_vars() {
            return Some(match topic {
                Some(topic) => topic_only_snapshot(topic),
                None => Arc::clone(&NO_READONLY_CAPTURES),
            });
        }
        let mut record: Vec<(Symbol, ReadonlyKind)> = Vec::new();
        for sym in written_free_vars(code) {
            if let Some(kind) = self.readonly_kind_sym(sym)
                && !record.iter().any(|(s, _)| *s == sym)
            {
                record.push((sym, kind));
            }
        }
        Some(if record.is_empty() && topic.is_none() && bound_reads.is_empty() {
            Arc::clone(&NO_READONLY_CAPTURES)
        } else {
            snapshot_with_topic(record, false, topic, bound_reads)
        })
    }

    /// The scalar free variables of `code` that name a value with no container
    /// of its own in the running frame.
    // Cost: O(v), v = free variables of `code`; O(1) when nothing is readonly.
    fn containerless_reads(&self, code: &CompiledCode) -> Vec<(Symbol, ReadonlyKind)> {
        if self.no_readonly_vars() {
            return Vec::new();
        }
        code.free_var_syms
            .iter()
            .filter(|sym| is_reconcilable(**sym))
            .filter_map(|sym| Some((*sym, self.readonly_kind_sym(*sym)?)))
            .filter(|(_, kind)| *kind != ReadonlyKind::Alias)
            .collect()
    }

    /// Snapshot the readonly marks of the frame a declaration (a method, a
    /// routine) registers in. The compiled body -- and so the set of variables
    /// it writes -- may not exist yet, so every reconcilable mark is kept and
    /// the call narrows it.
    // Cost: O(r), r = names currently marked readonly; O(1) when none is.
    pub(crate) fn capture_declaring_readonly_state(&self) -> CapturedReadonly {
        if self.no_readonly_vars() {
            return Arc::clone(&NO_READONLY_AT_DECLARATION);
        }
        let record: Vec<(Symbol, ReadonlyKind)> = self
            .readonly_vars
            .borrow()
            .iter()
            .filter(|(sym, _)| is_reconcilable(*sym))
            .collect();
        if record.is_empty() {
            Arc::clone(&NO_READONLY_AT_DECLARATION)
        } else {
            snapshot(record, true)
        }
    }

    /// Put the variables `code` writes into the readonly state `record` holds
    /// (see the module doc). Must run inside the call's readonly frame (after
    /// `push_call_frame`), so the changes are journaled and the caller's marks
    /// are restored on return.
    ///
    /// A name the record lacks was writable where it was taken. A creation-time
    /// record clears any mark on it. A declaration-time snapshot clears a
    /// [`ReadonlyKind::Alias`] mark (a parameter or loop alias of some running
    /// frame) and any mark a running routine made: an immutable-kind mark made
    /// outside them describes the binding itself (`my $x := 42`), which may be
    /// made after the declaration registered.
    // Cost: O(w * r), w = scalar free variables `code` writes, r = record size
    // (both tiny); O(1) when nothing is readonly.
    pub(crate) fn reconcile_captured_readonly(
        &mut self,
        record: Option<&CapturedReadonly>,
        code: &CompiledCode,
    ) {
        self.reconcile_captured_readonly_ex(record, code, false);
    }

    /// [`Self::reconcile_captured_readonly`] for an `is rw` routine: every
    /// free variable it READS is reconciled too, since its return value may be
    /// that variable's container, written by the caller after the call
    /// (`method level() is rw { $level }` then `$o.level = 5` from a frame
    /// with its own readonly `$level` parameter — Lumberjack's
    /// `for ... -> $level { $foo.log-level = $level }`).
    // Cost: O(v * r), v = scalar free variables `code` names, r = record size.
    pub(crate) fn reconcile_captured_readonly_ex(
        &mut self,
        record: Option<&CapturedReadonly>,
        code: &CompiledCode,
        include_reads: bool,
    ) {
        let Some(record) = record else {
            return;
        };
        // The topic a block writes is its creation scope's (#19067). A call
        // with an argument rebinds `$_` and sets its mark again afterwards.
        if let Some(wanted) = record.topic {
            let topic = crate::symbol::wk::topic();
            if self.readonly_kind_sym(topic) != wanted {
                match wanted {
                    Some(kind) => self.mark_readonly_sym_with(topic, kind),
                    None => self.unmark_readonly_sym(topic),
                }
            }
        }
        self.reconcile_captured_names(record, code, include_reads);
    }

    /// Put the outer variables the body of the gather `list` writes into the
    /// readonly state they had where the `gather` was evaluated. Runs on the
    /// empty state of [`Self::take_readonly_state`].
    // Cost: O(w * r), w = scalar free variables the body writes, r = record size.
    pub(crate) fn enter_gather_readonly(&mut self, list: &crate::value::LazyList) {
        if let Some(origin) = &list.origin
            && let Some(code) = &list.compiled_code
        {
            self.reconcile_captured_readonly(origin.readonly.as_ref(), code);
        }
    }

    /// [`Self::reconcile_captured_readonly_ex`] for the variables other than
    /// the topic, which a `.map` or `.grep` binds itself.
    // Cost: O(v * r), v = scalar free variables `code` names, r = record size.
    pub(crate) fn reconcile_captured_names(
        &mut self,
        record: &CapturedReadonly,
        code: &CompiledCode,
        include_reads: bool,
    ) {
        for (sym, kind) in &record.bound_reads {
            if self.readonly_kind_sym(*sym) != Some(*kind) {
                self.mark_readonly_sym_with(*sym, *kind);
            }
        }
        // Nothing written (and, without `include_reads`, nothing to read back): the
        // loop below would walk an empty list after building it.
        if !include_reads && !writes_free_vars(code) {
            return;
        }
        if record.marks.is_empty() && self.no_readonly_vars() {
            return;
        }
        let reads = include_reads
            .then(|| {
                code.free_var_syms
                    .iter()
                    .copied()
                    .filter(|s| is_reconcilable(*s))
            })
            .into_iter()
            .flatten();
        for sym in written_free_vars(code).chain(reads) {
            let wanted = record
                .marks
                .iter()
                .find(|(s, _)| *s == sym)
                .map(|(_, k)| *k);
            let current = self.readonly_kind_sym(sym);
            if current == wanted {
                continue;
            }
            match (wanted, current) {
                (Some(kind), _) => self.mark_readonly_sym_with(sym, kind),
                (None, Some(ReadonlyKind::Alias)) => self.unmark_readonly_sym(sym),
                (None, Some(_)) if !record.at_declaration => self.unmark_readonly_sym(sym),
                // The mark of a caller's parameter bound to a value, which says
                // as little about this variable as an alias's does.
                (None, Some(_)) if self.unmarked_outside_routines(sym) => {
                    self.unmark_readonly_sym(sym)
                }
                (None, _) => {}
            }
        }
    }
}
