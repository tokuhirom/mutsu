//! ADR-9291 D3: `$t := $u` between two plain scalar locals of the routine
//! compiles to one `OpCode::BindLocalScalar`.
//!
//! The general bind is six ops (`MarkScalarBindContext; MarkRebindContext;
//! GetLocal(u); ContainerizePair; WrapVarRef; SetLocal(t)`) whose store
//! resolves both names through the env, the unit-lexical world and the alias
//! tables on every execution: about 16k instructions for a rebind inside a
//! loop. The fused op binds slot to slot when neither slot has a name-based
//! reader and the source already holds its cell (the VM checks both), and
//! otherwise runs exactly those six ops. `MUTSU_BIND_LOCAL_SLOT=off` keeps
//! the six ops (`compile_inputs::environment_fingerprint`).

use crate::opcode::OpCode;
use crate::value::Value;

/// Whether D3 is on (`MUTSU_BIND_LOCAL_SLOT=off` says no).
fn enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| std::env::var("MUTSU_BIND_LOCAL_SLOT").as_deref() != Ok("off"))
}

/// Whether a local's name is a plain `$` scalar of the routine: no sigil
/// other than the implicit `$`, no twigil, not the topic, not qualified and
/// not a compiler temporary.
// Cost: O(n), n = chars of the name.
fn plain_scalar_name(name: &str) -> bool {
    name.chars()
        .next()
        .is_some_and(|c| c.is_alphabetic() || c == '_')
        && name != "_"
        && !name.starts_with("__")
        && !name.contains("::")
}

/// Whether `name` is declared `int` / `int64` / `num` / `num64` / `str`: a
/// native source of `$t := $i` (#22399). Its first bind, while the slot
/// still holds a bare value, runs the general store, which gives the slot a
/// cell carrying the native constraint; later binds take that cell, as for
/// an untyped source.
// Cost: O(1) plus the name's length.
fn native_source(c: &super::Compiler, name: &str) -> bool {
    use crate::binding_desc::DeclaredConstraint as Dc;
    c.local_types.get(name).is_some_and(|t| {
        matches!(
            Dc::classify(t),
            Dc::NativeInt | Dc::NativeNum | Dc::NativeStr
        )
    })
}

impl super::Compiler {
    /// Let the declaration of `name` among the ops from `start` on keep the
    /// type registered under the name, which an untyped one drops.
    // Cost: O(n), n = the ops from `start` on.
    pub(super) fn keep_registered_type(&mut self, start: usize, name: &str) {
        let declared = Value::str(name.to_string());
        for op in &mut self.code.ops[start..] {
            if let OpCode::SetVarDynamic {
                name_idx,
                type_follows,
                ..
            } = op
                && self.code.constants[*name_idx as usize] == declared
            {
                *type_follows = true;
            }
        }
    }

    /// Check the value on the stack against the declared type of the parameter
    /// `target`, which a `:=` is about to bind (`-> Int $x is rw { $x := "a" }`).
    /// The container of such a parameter may be of another type, or of none.
    // Cost: O(1) plus the name's length.
    pub(super) fn emit_param_rebind_check(&mut self, target: &str) {
        let own_slot = self.local_map.get(target).copied();
        let ty = match self.rebindable_typed_params.get(target) {
            // A `my $x` in the body is another variable, in a slot of its own.
            Some((ty, slot)) if *slot == own_slot => ty.clone(),
            None if own_slot.is_none() => match self.enclosing_rebindable_types.get(target) {
                Some(ty) => ty.clone(),
                None => return,
            },
            _ => return,
        };
        if ty.is_empty() || target.starts_with(['@', '%', '&']) {
            return;
        }
        let type_idx = self.checked_type_constant(&ty);
        let name_idx = self.code.add_constant(Value::str(format!("${target}")));
        self.code
            .emit(OpCode::TypeCheckBind(type_idx, Some(name_idx)));
    }

    /// Replace the general bind just emitted for `target` (the six ops in the
    /// module docs) with `BindLocalScalar`, when both names are plain,
    /// untyped scalar locals that are not sigilless (the source may also be
    /// a native `int` / `num` / `str`, [`native_source`]).
    // Cost: O(1) plus the names' length.
    pub(super) fn fuse_bind_local_scalar(&mut self, target: &str) {
        if !enabled() || self.rebindable_typed_params.contains_key(target) {
            return;
        }
        if self.fuse_bind_local_value(target) || self.fuse_bind_local_aggregate(target) {
            return;
        }
        let n = self.code.ops.len();
        if n < 6 {
            return;
        }
        let [
            OpCode::MarkScalarBindContext,
            OpCode::MarkRebindContext { .. },
            read,
            OpCode::ContainerizePair,
            OpCode::WrapVarRef { name_idx, slot, .. },
            OpCode::SetLocal(target_slot),
        ] = &self.code.ops[n - 6..]
        else {
            return;
        };
        let (name_idx, target_slot) = (*name_idx, *target_slot);
        // `$t := $w` of a variable this chunk does not own (ADR-9291 D11):
        // read by name and wrapped by name. The fused op keeps reading it by
        // name until the routine's finalize gives the name a `GetLexFree`
        // slot (`apply_lexsub_free_slot_plan` fills `source`). The source's
        // own checks (its type, its readonly verdict) are the op's, at run
        // time.
        if let OpCode::GetGlobal(read_name, _) = read
            && *read_name == name_idx
            && *slot == u32::MAX
        {
            let name = self.code.const_sym(name_idx);
            if name.with_str(|name| {
                plain_scalar_name(name)
                    && !self.sigilless_locals.contains(name)
                    && !self.code.locals.iter().any(|l| l == name)
            }) && self.fusable_target(target, target_slot)
            {
                self.code.ops[n - 6] = OpCode::BindLocalScalar {
                    target: target_slot,
                    source: u32::MAX,
                    name_idx,
                    lex_free: true,
                };
                self.code.ops.truncate(n - 5);
                self.code.op_lines.truncate(n - 5);
            }
            return;
        }
        let OpCode::GetLocal(source) = read else {
            return;
        };
        let source = *source;
        if *slot != source || source == target_slot {
            return;
        }
        let Some(source_name) = self.code.locals.get(source as usize).cloned() else {
            return;
        };
        let untyped = |c: &Self, name: &str| {
            c.local_types
                .get(name)
                .is_none_or(|t| matches!(t.as_str(), "Any" | "Mu"))
        };
        if self
            .code
            .locals
            .get(target_slot as usize)
            .map(String::as_str)
            != Some(target)
            || !plain_scalar_name(target)
            || !plain_scalar_name(&source_name)
            || !untyped(self, target)
            || !(untyped(self, &source_name) || native_source(self, &source_name))
            || self.sigilless_locals.contains(target)
            || self.sigilless_locals.contains(source_name.as_str())
        {
            return;
        }
        // Overwrite the first op and drop the rest (`op_lines` stays in step);
        // nothing jumps into the middle of a statement's own bind sequence.
        debug_assert!(self.fusable_target(target, target_slot));
        self.code.ops[n - 6] = OpCode::BindLocalScalar {
            target: target_slot,
            source,
            name_idx,
            lex_free: false,
        };
        self.code.ops.truncate(n - 5);
        self.code.op_lines.truncate(n - 5);
    }

    /// Whether `target`, compiled to `target_slot`, is a bind target the
    /// fused ops take: a plain, untyped, non-sigilless scalar local.
    // Cost: O(1) plus the name's length.
    fn fusable_target(&self, target: &str, target_slot: u32) -> bool {
        self.code
            .locals
            .get(target_slot as usize)
            .map(String::as_str)
            == Some(target)
            && plain_scalar_name(target)
            && self
                .local_types
                .get(target)
                .is_none_or(|t| matches!(t.as_str(), "Any" | "Mu"))
            && !self.sigilless_locals.contains(target)
    }

    /// A bind to an aggregate variable (`$t := @a`, `$t := %h`): the general
    /// bind is the six ops of `BindLocalScalar`, with a `Decont` after the
    /// source load for an `@` source, which becomes `BindLocalAggregate`
    /// when the target is a plain, untyped, non-sigilless scalar local and
    /// the source a plain, untyped `@`/`%` local.
    // Cost: O(1) plus the names' length.
    fn fuse_bind_local_aggregate(&mut self, target: &str) -> bool {
        let n = self.code.ops.len();
        if n < 6 {
            return false;
        }
        let decont = n >= 7 && matches!(self.code.ops[n - 4], OpCode::Decont);
        let len = if decont { 7 } else { 6 };
        let (head, tail) = self.code.ops[n - len..].split_at(3);
        let [
            OpCode::MarkScalarBindContext,
            OpCode::MarkRebindContext { .. },
            OpCode::GetLocal(source),
        ] = head
        else {
            return false;
        };
        let tail = if decont { &tail[1..] } else { tail };
        let [
            OpCode::ContainerizePair,
            OpCode::WrapVarRef { name_idx, slot, .. },
            OpCode::SetLocal(target_slot),
        ] = tail
        else {
            return false;
        };
        let (source, name_idx, target_slot) = (*source, *name_idx, *target_slot);
        if *slot != source || source == target_slot {
            return false;
        }
        let Some(source_name) = self.code.locals.get(source as usize).cloned() else {
            return false;
        };
        let untyped = |c: &Self, name: &str| {
            c.local_types
                .get(name)
                .is_none_or(|t| matches!(t.as_str(), "Any" | "Mu"))
        };
        let aggregate = source_name
            .strip_prefix(['@', '%'])
            .is_some_and(plain_scalar_name);
        if self
            .code
            .locals
            .get(target_slot as usize)
            .map(String::as_str)
            != Some(target)
            || !plain_scalar_name(target)
            || !aggregate
            || !untyped(self, target)
            || !untyped(self, &source_name)
            || self.sigilless_locals.contains(target)
        {
            return false;
        }
        self.code.ops[n - len] = OpCode::BindLocalAggregate {
            target: target_slot,
            source,
            name_idx,
            decont,
        };
        self.code.ops.truncate(n - len + 1);
        self.code.op_lines.truncate(n - len + 1);
        true
    }

    /// A bind to a value (`$t := 5`, `$t := nqp::atpos(...)`): its store is
    /// `ContainerizePair; SetLocal(t)` after the source expression, which
    /// becomes `BindLocalValue { target }` for a plain, untyped, non-sigilless
    /// scalar local. The VM takes its slot path only when it sees both bind
    /// marks set, so a store reached without them runs as before.
    // Cost: O(1) plus the name's length.
    fn fuse_bind_local_value(&mut self, target: &str) -> bool {
        let n = self.code.ops.len();
        if n < 3 {
            return false;
        }
        let [
            prev,
            OpCode::ContainerizePair,
            OpCode::SetLocal(target_slot),
        ] = &self.code.ops[n - 3..]
        else {
            return false;
        };
        // A variable source is `BindLocalScalar`'s (or the general store's).
        if matches!(prev, OpCode::WrapVarRef { .. }) {
            return false;
        }
        let target_slot = *target_slot;
        let untyped = self
            .local_types
            .get(target)
            .is_none_or(|t| matches!(t.as_str(), "Any" | "Mu"));
        if self
            .code
            .locals
            .get(target_slot as usize)
            .map(String::as_str)
            != Some(target)
            || !plain_scalar_name(target)
            || !untyped
            || self.sigilless_locals.contains(target)
        {
            return false;
        }
        // A source that is one pure load (a constant, a local) runs nothing
        // that could consume the marks between them and the store: fold the
        // two marks into the op, which then sets them itself on its general
        // path.
        let marks_folded = n >= 5
            && matches!(prev, OpCode::LoadConst(_) | OpCode::GetLocal(_))
            && matches!(
                &self.code.ops[n - 5..n - 3],
                [
                    OpCode::MarkScalarBindContext,
                    OpCode::MarkRebindContext { .. }
                ]
            );
        self.code.ops[n - 2] = OpCode::BindLocalValue {
            target: target_slot,
            marks_folded,
        };
        self.code.ops.truncate(n - 1);
        self.code.op_lines.truncate(n - 1);
        if marks_folded {
            self.code.ops.drain(n - 5..n - 3);
            self.code.op_lines.drain(n - 5..n - 3);
        }
        true
    }
}
