//! The place where the compiler turns a name into an instruction that looks it
//! up while the program runs (ADR-23781 D2).
//!
//! Every such instruction carries a [`ByNameReason`]. No other module may build
//! one (`scripts/check-by-name-ops.sh`): a new use states its reason here, and
//! a gap is closed by deleting its variant.

use super::*;
use crate::opcode::ByNameReason;

/// Why the variable `name`, spelled as the compiler stores it (no `$`), is
/// looked up by name, if its spelling alone says so. `None` for a plain
/// lexical: its scope decides.
// Cost: O(n), n = length of the name.
fn spelled_reason(name: &str) -> Option<ByNameReason> {
    if name.starts_with(crate::term_names::LEXICAL_TYPE_PREFIX) {
        return Some(ByNameReason::LexicalType);
    }
    if name.starts_with(crate::term_names::TERM_PREFIX) {
        return Some(ByNameReason::Term);
    }
    if name.starts_with("__mutsu_") {
        return Some(ByNameReason::Temporary);
    }
    if name.starts_with("__ANON_") {
        return Some(ByNameReason::SlotlessDeclaration);
    }
    let bare = name.strip_prefix(['@', '%', '&']).unwrap_or(name);
    match bare.as_bytes().first() {
        Some(b'*') if bare.len() > 1 => Some(ByNameReason::Dynamic),
        // `$=data` is a lexical its unit declares (`declare_unit_data`).
        Some(b'=') if bare == "=data" => None,
        Some(b'?' | b'=') if bare.len() > 1 => Some(ByNameReason::CompileTimeVariable),
        Some(b'!' | b'.') if bare.len() > 1 => Some(ByNameReason::Attribute),
        _ if matches!(bare, "_" | "/" | "!") => Some(ByNameReason::RoutineVariable),
        _ => bare.split_once("::").map(|(first, _)| {
            if crate::compile_shared::is_pseudo_package_name(first) {
                ByNameReason::PseudoPackage
            } else {
                ByNameReason::PackageVariable
            }
        }),
    }
}

impl Compiler {
    /// Why the variable `name`, spelled as the compiler stores it, is looked up
    /// by name.
    // Cost: O(n + s), n = length of the name, s = scopes around this point.
    fn variable_reason(&self, name: &str) -> ByNameReason {
        spelled_reason(name).unwrap_or_else(|| self.lexical_reason(name))
    }

    /// Which scope declares the plain lexical `name`, for one that has no place.
    // Cost: O(s), s = scopes around this point.
    fn lexical_reason(&self, name: &str) -> ByNameReason {
        if self.local_scopes.iter().any(|scope| scope.declares(name)) {
            ByNameReason::SlotlessLexical
        } else if self.enclosing_local_names.contains(name) {
            ByNameReason::EnclosingLexical
        } else if self.in_eval_lineage {
            ByNameReason::OutsideEval
        } else if self.detached_from_scopes {
            ByNameReason::DetachedLexical
        } else {
            ByNameReason::Undeclared
        }
    }

    /// The reason of the name in constant `name_idx`.
    // Cost: O(n), n = length of the name.
    fn constant_name_reason(&self, name_idx: u32) -> ByNameReason {
        self.code.constants[name_idx as usize]
            .as_str()
            .map_or(ByNameReason::Undeclared, |name| self.variable_reason(name))
    }

    /// Read the variable `name`, which has no slot, under the key the current
    /// package gives it.
    // Cost: O(n), n = length of the name.
    pub(super) fn emit_variable_read_by_name(&mut self, name: &str) -> usize {
        // The reason is that of the name as written: a bare `$x` in package
        // `P` is keyed `P::x` without being a package variable.
        let reason = self.variable_reason(name);
        let name_idx = self
            .code
            .add_constant(Value::str(self.qualify_variable_name(name)));
        self.code.emit(OpCode::GetGlobal(name_idx, reason))
    }

    /// The store counterpart of [`Self::emit_variable_read_by_name`].
    // Cost: O(n), n = length of the name.
    pub(super) fn emit_variable_store_by_name(&mut self, name: &str) -> usize {
        let reason = self.variable_reason(name);
        let name_idx = self
            .code
            .add_constant(Value::str(self.qualify_variable_name(name)));
        self.code.emit(OpCode::SetGlobal(name_idx, reason))
    }

    /// Read the variable whose storage name is constant `name_idx`.
    // Cost: O(n), n = length of the name.
    pub(super) fn emit_read_by_name(&mut self, name_idx: u32) -> usize {
        let reason = self.constant_name_reason(name_idx);
        self.code.emit(OpCode::GetGlobal(name_idx, reason))
    }

    /// Store into the variable whose storage name is constant `name_idx`.
    // Cost: O(n), n = length of the name.
    pub(super) fn emit_store_by_name(&mut self, name_idx: u32) -> usize {
        let reason = self.constant_name_reason(name_idx);
        self.code.emit(OpCode::SetGlobal(name_idx, reason))
    }

    /// Store the initial value of a declaration that has no slot.
    // Cost: O(1).
    pub(super) fn emit_slotless_declaration_store(&mut self, name_idx: u32) -> usize {
        self.code.emit(OpCode::SetGlobal(
            name_idx,
            ByNameReason::SlotlessDeclaration,
        ))
    }

    /// Store into the package symbol of an `our` declaration.
    // Cost: O(1).
    pub(super) fn emit_our_store(&mut self, name_idx: u32) -> usize {
        self.code
            .emit(OpCode::SetGlobal(name_idx, ByNameReason::PackageVariable))
    }

    /// Read a type an enclosing scope declared, under its plain name, so that a
    /// closure captures it.
    // Cost: O(1).
    pub(super) fn emit_lexical_type_read(&mut self, name_idx: u32) -> usize {
        self.code
            .emit(OpCode::GetGlobal(name_idx, ByNameReason::LexicalType))
    }

    /// Read the type an enclosing routine captured as `::T`.
    // Cost: O(1).
    pub(super) fn emit_enclosing_type_capture_read(&mut self, name_idx: u32) -> usize {
        self.code
            .emit(OpCode::GetGlobal(name_idx, ByNameReason::TypeCapture))
    }

    /// [`Self::emit_read_by_name`] that keeps a pending bind token whole.
    // Cost: O(n), n = length of the name.
    pub(super) fn emit_deferred_read_by_name(&mut self, name_idx: u32) -> usize {
        let reason = self.constant_name_reason(name_idx);
        self.code.emit(OpCode::GetGlobalDeferred(name_idx, reason))
    }

    /// Make the by-name read at `at` a deferred one.
    // Cost: O(1).
    pub(super) fn defer_read_by_name(&mut self, at: usize) {
        if let OpCode::GetGlobal(name_idx, reason) = self.code.ops[at] {
            self.code.ops[at] = OpCode::GetGlobalDeferred(name_idx, reason);
        }
    }

    /// Publish an `our` variable or a `constant` whose container is final.
    // Cost: O(n), n = length of the name.
    pub(super) fn emit_publish_by_name(&mut self, name_idx: u32, constant: bool) -> usize {
        let reason = match self.constant_name_reason(name_idx) {
            // The bare name of a package symbol, as opposed to a lexical.
            ByNameReason::EnclosingLexical
            | ByNameReason::SlotlessLexical
            | ByNameReason::OutsideEval
            | ByNameReason::DetachedLexical
            | ByNameReason::Undeclared => ByNameReason::PackageVariable,
            reason => reason,
        };
        self.code.emit(OpCode::SetGlobalRaw {
            name_idx,
            constant,
            reason,
        })
    }

    /// Resolve a bare word at run time.
    // Cost: O(1).
    pub(super) fn emit_bare_word(&mut self, name_idx: u32) -> usize {
        self.code
            .emit(OpCode::GetBareWord(name_idx, ByNameReason::BareWord))
    }

    /// [`Self::emit_bare_word`] where a `$` variable of that name is in scope.
    // Cost: O(1).
    pub(super) fn emit_bare_word_over_scalar(&mut self, name_idx: u32) -> usize {
        self.code.emit(OpCode::GetBareWordOverScalar(
            name_idx,
            ByNameReason::BareWord,
        ))
    }
}
