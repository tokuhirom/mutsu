//! The package that the head of a qualified name (`P` of `$P::q`) means in the
//! scope that wrote it (`CompiledCode::written_packages`, #24689).

use super::*;
use crate::opcode::{CompiledCode, OpCode};

impl Compiler {
    /// The packages that scopes around this frame declare and qualified names
    /// of `code`, this frame's finished chunk, start with. A `P` that the frame
    /// declares itself is left to the env, which has it when the name is read.
    // Cost: O(c + q * (s + o)), c = the chunk's constants and closures, q = the
    // qualified names of both, s = scope frames, o = ops of the chunk.
    pub(super) fn written_packages(&self, code: &CompiledCode) -> Vec<(Symbol, Symbol)> {
        if self.enclosing_scopes.is_empty() && self.declaring_scopes.is_empty() {
            return Vec::new();
        }
        let mut found: Vec<(Symbol, Symbol)> = Vec::new();
        for constant in &code.constants {
            let Some(head) = constant.as_str().and_then(qualifier_head) else {
                continue;
            };
            let head_sym = Symbol::intern(head);
            if found.iter().any(|(seen, _)| *seen == head_sym)
                || self.class_body_types.contains_key(head)
                || self
                    .local_scopes
                    .iter()
                    .any(|frame| frame.type_in_scope(head).is_some())
                || declares_package(code, head)
            {
                continue;
            }
            let full = self
                .enclosing_scopes
                .iter()
                .rev()
                .chain(self.declaring_scopes.iter().rev())
                .find(|frame| frame.type_in_scope(head).is_some())
                .and_then(|frame| {
                    frame
                        .package_named(head)
                        .or_else(|| frame.declared_type(head))
                });
            if let Some(full) = full {
                found.push((head_sym, Symbol::intern(full)));
            }
        }
        // A block that `map` or `grep` inlines runs as part of this code.
        for &(head, full) in code
            .closure_compiled_codes
            .iter()
            .filter(|closure| !closure.is_routine)
            .flat_map(|closure| &closure.written_packages)
        {
            if !found.iter().any(|(seen, _)| *seen == head)
                && !declares_package(code, head.as_str())
            {
                found.push((head, full));
            }
        }
        found
    }
}

/// `P` of the name `$P::q`, with or without a sigil. A string of the program
/// that looks like one gives a head nothing asks for.
// Cost: O(n), n = length of the text.
fn qualifier_head(text: &str) -> Option<&str> {
    let (head, member) = text.split_once("::")?;
    let head = head.strip_prefix(['$', '@', '%', '&']).unwrap_or(head);
    let identifier = head.starts_with(|c: char| c.is_alphabetic() || c == '_')
        && head
            .chars()
            .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''));
    (identifier && !member.is_empty() && !crate::compile_shared::is_pseudo_package_name(head))
        .then_some(head)
}

/// Whether a block of `code` declares a package or a lexical class `head`.
// Cost: O(o), o = ops of the chunk.
fn declares_package(code: &CompiledCode, head: &str) -> bool {
    let spelled = |name: &str| name.split('\u{0}').next() == Some(head);
    code.ops.iter().any(|op| match op {
        OpCode::RegisterPackage { name_idx } | OpCode::RegisterPackageMy { name_idx } => code
            .constants[*name_idx as usize]
            .as_str()
            .is_some_and(spelled),
        _ => false,
    }) || code
        .class_decl_plans
        .iter()
        .any(|plan| plan.name.as_str() == head)
}
