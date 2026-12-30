//! Reads of a method's captured variables in a compiled body (#21833).
//!
//! `my $k = 5; class A { method f($x) { $k + $x } }`: the method's frame
//! installs the capture of the scope that declares the class into its env and
//! reads `$k` there by name. A compiled body has no env, so it reads the
//! binding from the capture itself (`MethodDef::declared_capture_binding`),
//! which a re-entry of the declaring routine replaces and every plan sees.
//!
//! The frame's by-name chain asks other stores ahead of its env: a file's own
//! lexicals, a class body's `my`, an imported lexical, an `our` scalar. A run
//! is refused while any of them knows a name the body reads
//! ([`Interpreter::spec_captures_answer`]), unless it is the same variable. A
//! class body's own `my` is read from the list of them that every method frame
//! of the class is seeded with (`class_body_statics_plan`).

use super::vm_spec_body::SOp;
use super::vm_spec_exec::SpecRun;
use super::vm_spec_ops::{KeyFrom, SpecBody};
use super::vm_spec_target::SpecTarget;
use super::*;
use crate::symbol::Symbol;
use crate::vm::vm_method_frame_plan::LocalInit;
use std::sync::atomic::Ordering::Relaxed;

/// Whether upvalue `index` of `body` is a plain variable, which the method
/// `target` reads from around it.
// Cost: O(1).
pub(super) fn reads_capture(target: &SpecTarget<'_>, body: &CompiledCode, index: u32) -> bool {
    target.is_method()
        && body.upvalue_syms.get(index as usize).is_some_and(|sym| {
            !crate::qualified::is_qualified(*sym)
                && sym.with_str(|name| {
                    name.strip_prefix(['@', '%'])
                        .unwrap_or(name)
                        .starts_with(|c: char| c.is_alphabetic() || c == '_')
                })
        })
}

/// `op`, a subscript of an upvalue compiled as a closure's, as the method
/// `target` runs it: a key that is a parameter is found by the frame plan.
/// `None` when the variable is not read from the capture.
// Cost: O(1).
pub(super) fn method_element_op(
    target: &SpecTarget<'_>,
    body: &CompiledCode,
    op: SOp,
    (locals, inv_offset): (&[LocalInit], usize),
) -> Option<SOp> {
    let (SOp::KeyUpvalue { i, .. } | SOp::IndexUpvalue { i, .. }) = op else {
        return None;
    };
    if !reads_capture(target, body, u32::from(i)) {
        return None;
    }
    let SOp::KeyUpvalue {
        key: KeyFrom::Param(slot),
        ..
    } = op
    else {
        return Some(op);
    };
    let Some(LocalInit::Param(p)) = locals.get(usize::from(slot)) else {
        return None;
    };
    let p = *p as usize;
    if target.def.param_defs.get(p).is_none_or(|pd| {
        pd.named
            || pd.slurpy
            || pd.double_slurpy
            || crate::opcode::FastParamCheck::is_copied_array(pd)
    }) {
        return None;
    }
    let key = KeyFrom::Param(u8::try_from(p.checked_sub(inv_offset)?).ok()?);
    Some(SOp::KeyUpvalue { i, key })
}

/// The upvalues the ops of a method's body read, each once.
// Cost: O(n * c), n = ops, c = the captured variables read.
pub(super) fn captured_of(target: &SpecTarget<'_>, ops: &[SOp]) -> Box<[u16]> {
    let mut out = Vec::new();
    if target.is_method() {
        for op in ops {
            if let SOp::Upvalue(i) | SOp::KeyUpvalue { i, .. } | SOp::IndexUpvalue { i, .. } = op
                && !out.contains(i)
            {
                out.push(*i);
            }
        }
    }
    out.into_boxed_slice()
}

impl Interpreter {
    /// What upvalue `i` of the method being run holds; `None` when the frame
    /// has to read it.
    // Cost: O(1), two hash probes and a cell read; O(s) for a variable of the
    // class body, s = those of the class.
    pub(super) fn spec_captured_read(&self, run: &SpecRun<'_>, i: u16) -> Option<Value> {
        let sym = *run.body.upvalue_syms.get(usize::from(i))?;
        let v = run
            .target
            .def
            .declared_capture_binding(sym)
            .or_else(|| self.kept_class_body_static(run.target.owner, sym))?
            .deref_clone();
        (!v.is_lazy_thunk_value() && !v.is_proxy_value()).then(|| v.into_deref())
    }

    /// Whether the frame of a method running `spec` would find every captured
    /// variable the body reads where [`Self::spec_captured_read`] does.
    // Cost: O(c), c = the captured variables read: a name probe each of the
    // stores that hold anything.
    #[inline]
    pub(super) fn spec_captures_answer(
        &mut self,
        spec: &SpecBody,
        target: &SpecTarget<'_>,
        body: &CompiledCode,
    ) -> bool {
        spec.captured.is_empty() || self.captures_answer(spec, target, body)
    }

    // Cost: as `spec_captures_answer`; the stores with a generation are asked
    // again only once one of them was written.
    fn captures_answer(
        &mut self,
        spec: &SpecBody,
        target: &SpecTarget<'_>,
        body: &CompiledCode,
    ) -> bool {
        // (World generations: the body is shared between threads.)
        let generation = self
            .lexicals
            .unit_lexicals
            .generation()
            .wrapping_add(self.lexicals.package_lexicals.generation())
            .wrapping_add(self.lexicals.class_body_static_types.generation());
        let checked = spec.captures_checked.load(Relaxed) == generation;
        if !checked {
            // Its plan is kept for the reads.
            self.class_body_statics_plan_sym(target.owner);
        }
        let ok = spec.captured.iter().all(|i| {
            body.upvalue_syms.get(usize::from(*i)).is_some_and(|sym| {
                sym.with_str(|name| {
                    self.lexsub_free_cache_guards_hold(name)
                        && !self
                            .module
                            .module_imported_lexical_names
                            .contains_name(name)
                        && !self.lexicals.our_scalar_cell_names.contains(name)
                        && (checked || self.capture_is_the_binding(target, *sym, name))
                })
            })
        });
        if ok && !checked {
            spec.captures_checked.store(generation, Relaxed);
        }
        ok
    }

    /// Whether the stores the frame's by-name chain asks ahead of its env
    /// answer `name` from the method's own binding, or not at all.
    // Cost: O(1) expected; O(u) for a name of a file's scope, u = the files
    // with lexicals.
    fn capture_is_the_binding(&self, target: &SpecTarget<'_>, sym: Symbol, name: &str) -> bool {
        let units = self.lexicals.unit_lexicals.read();
        match target.def.declared_capture_binding(sym) {
            Some(held) => {
                !self.lexicals.package_lexicals.read().contains_name(name)
                    && (!units.contains_name(name)
                        // One cell is one declaration: the file's store holds
                        // the very variable the method captured.
                        || held.is_container_ref()
                            && units.values().any(|cells| {
                                cells.get(name).is_some_and(|cell| cell.same_binding(&held))
                            }))
            }
            None => {
                !units.contains_name(name)
                    && self
                        .types
                        .role_method_scope(target.owner, target.def)
                        .is_none()
                    && self.kept_class_body_static(target.owner, sym).is_some()
            }
        }
    }
}
