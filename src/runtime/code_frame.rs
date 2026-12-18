use crate::value::{FunctionDefHostExt};
use crate::compiled_lazy::RoutineBodySlot;
use super::*;

/// The code object a call frame exposes through `callframe().code`,
/// `&?ROUTINE` / `&?BLOCK` and the backtrace, held on `block_stack` and in
/// `CallFrameEntry::code`.
///
/// A *named* routine call used to build its `Sub` eagerly on entry:
/// `Value::make_sub(.., params.clone(), param_defs.clone(), .., clone_env())`
/// -- a `Gc` allocation, two `Vec` deep clones and, because `clone_env`
/// flattens, a whole-lexical-scope map clone whenever the caller's env was a
/// scoped overlay (every call made from inside another routine). Almost no
/// call ever reads the object: the vendored `Test.rakumod`'s assertion loop
/// paid ~16k instructions per assertion building and dropping two of them
/// (vendor-real-test-module-flip, #7554). The frame now records what the
/// object would be built FROM and materializes on first read, caching the
/// result so repeated reads within the frame see one object.
#[derive(Clone)]
pub(crate) enum CodeFrame {
    /// An already-built code object (a closure/block body, or a routine the
    /// interpreter carrier dispatched).
    Ready(Value),
    /// A named routine's frame, built on demand.
    Lazy(std::sync::Arc<LazyRoutineCode>),
}

/// The ingredients of a named routine's `Sub` value, captured at call entry.
pub(crate) struct LazyRoutineCode {
    pub(crate) package: Symbol,
    pub(crate) name: Symbol,
    /// The routine being run: a refcount bump of the table's (or the OTF
    /// cache's) own `Arc`, so entry copies no signature vector. The
    /// `params` / `param_defs` the built `Sub` carries are read off it only
    /// if something materializes the frame.
    pub(crate) cf: std::sync::Arc<crate::opcode::CompiledFunction>,
    /// The caller's env as it was at call entry. An `Arc` bump of the live
    /// env: later writes to that env copy-on-write away from this handle, so
    /// it is the same snapshot the eager `clone_env()` took, minus the
    /// flatten -- which happens in `materialize` if anyone asks.
    pub(crate) env: Env,
    materialized: std::sync::OnceLock<Value>,
}

impl LazyRoutineCode {
    pub(crate) fn new(
        package: Symbol,
        name: Symbol,
        cf: std::sync::Arc<crate::opcode::CompiledFunction>,
        env: Env,
    ) -> Self {
        Self {
            package,
            name,
            cf,
            env,
            materialized: std::sync::OnceLock::new(),
        }
    }

    /// The cached code object, if a read has already built it.
    pub(crate) fn built(&self) -> Option<&Value> {
        self.materialized.get()
    }
}

impl CodeFrame {
    /// The routine's `(package, name)` without materializing: `Nil` for a
    /// `Ready` frame that is not a `Sub` (or a `Mixin` over one).
    pub(crate) fn routine_identity(&self) -> Option<(Symbol, Symbol)> {
        match self {
            CodeFrame::Lazy(l) => Some((l.package, l.name)),
            CodeFrame::Ready(v) => {
                let sd = match v.view() {
                    ValueView::Sub(sd) => Some(sd),
                    ValueView::Mixin(inner, _) => match inner.as_ref().view() {
                        ValueView::Sub(sd) => Some(sd),
                        _ => None,
                    },
                    _ => None,
                };
                sd.map(|sd| (sd.package, sd.name))
            }
        }
    }

    /// True when materializing yields a `Sub` (or a `Mixin` over one).
    pub(crate) fn is_sub(&self) -> bool {
        match self {
            CodeFrame::Lazy(_) => true,
            CodeFrame::Ready(v) => match v.view() {
                ValueView::Sub(_) => true,
                ValueView::Mixin(inner, _) => matches!(inner.as_ref().view(), ValueView::Sub(_)),
                _ => false,
            },
        }
    }

    /// Visit the `Value`s this frame roots for the cycle collector: the
    /// object itself when built, and the captured env's own (overlay) values
    /// for a lazy frame -- the parent tiers are rooted by the frames that own
    /// them.
    pub(crate) fn visit_roots(&self, visitor: &mut dyn crate::gc::RootVisitor) {
        match self {
            CodeFrame::Ready(v) => visitor.visit_value(v),
            CodeFrame::Lazy(l) => {
                if let Some(v) = l.built() {
                    visitor.visit_value(v);
                }
                l.env.visit_values(visitor);
            }
        }
    }
}

impl Interpreter {
    /// The code object for `frame`, building a lazy routine frame's `Sub` on
    /// first use exactly as the eager entry path used to: the routine's
    /// params/param_defs, an empty AST body, the caller env flattened to its
    /// full lexical view (a `callframe().code` must expose the whole scope,
    /// not a scoped overlay), and any role ever composed onto the routine
    /// re-applied.
    pub(crate) fn code_frame_value(&self, frame: &CodeFrame) -> Value {
        match frame {
            CodeFrame::Ready(v) => self.mark_multi_candidate_frame(v),
            CodeFrame::Lazy(l) => l
                .materialized
                .get_or_init(|| {
                    // The routine's own bytecode rides along, so the frame's
                    // code object can be called (`callframe(1).code()(...)`,
                    // Self::Recursion's `&_`), as `&?ROUTINE` can.
                    let mut data = Value::new_code_object(
                        l.package,
                        l.name,
                        l.cf.params.clone(),
                        l.cf.param_defs.clone(),
                        vec![],
                        false,
                        l.env.flattened(),
                    );
                    data.compiled_routine = Some(l.cf.clone());
                    // A frame of a multi: the proto's own frame (a `proto`
                    // with a block body runs as one) is the dispatcher, which
                    // its caller can call to dispatch again; a candidate's
                    // frame is a `.multi` candidate (Self::Recursion tells the
                    // two apart through `callframe`).
                    let short = l.name.resolve();
                    if self.has_multi_candidates_unindexed(&short) {
                        let proto_frame = self
                            .resolve_proto_function_shared(&short)
                            .and_then(|def| {
                                def.compiled_fn().map(|cf| {
                                    std::sync::Arc::ptr_eq(cf, &l.cf)
                                        || std::sync::Arc::ptr_eq(&cf.code, &l.cf.code)
                                })
                            })
                            .unwrap_or(false);
                        if proto_frame {
                            let dispatcher = self.resolve_code_var_unshadowed(&short);
                            if !dispatcher.is_nil() {
                                return dispatcher;
                            }
                        } else {
                            data.env
                                .insert("__mutsu_is_multi_candidate".to_string(), Value::TRUE);
                        }
                    }
                    let sub_val = Value::sub_value(crate::gc::Gc::new(data));
                    self.types.with_def_routine_cell(sub_val, l)
                })
                .clone(),
        }
    }

    /// A frame's ready code object, marked a `.multi` candidate when it is a
    /// candidate of a multi that runs as its own frame (the candidate a
    /// dispatch called carries no such mark, and Self::Recursion reads
    /// `callframe(1).code.?multi`). The dispatcher itself is left alone.
    // Cost: O(1) unless the name is a multi; then a proto lookup and one
    // `SubData` copy.
    fn mark_multi_candidate_frame(&self, value: &Value) -> Value {
        let ValueView::Sub(data) = value.view() else {
            return value.clone();
        };
        if data.is_bare_block
            || data.env.contains_key("__mutsu_is_multi_candidate")
            || data.name.as_str().is_empty()
        {
            return value.clone();
        }
        let short = data.name.resolve();
        if !self.has_multi_candidates_unindexed(&short) {
            return value.clone();
        }
        let is_proto = match (&data.compiled_routine, self.resolve_proto_function_shared(&short)) {
            (Some(cf), Some(def)) => def.compiled_fn().is_some_and(|pcf| {
                std::sync::Arc::ptr_eq(pcf, cf) || std::sync::Arc::ptr_eq(&pcf.code, &cf.code)
            }),
            _ => false,
        };
        if is_proto || data.compiled_routine.is_none() {
            return value.clone();
        }
        let mut new_data = (**data).clone();
        new_data
            .env
            .insert("__mutsu_is_multi_candidate".to_string(), Value::TRUE);
        Value::sub_value(crate::gc::Gc::new(new_data))
    }

}

impl crate::runtime::type_state::TypeState {
    /// `sub_val` sharing the composition cell of the registered routine
    /// `l` runs (ADR-11827): the frame's code object is that routine, so a
    /// `does` on it is seen here. The call path may run a copy of the def's
    /// compiled body, so the match is by body fingerprint. A frame whose
    /// routine has no such registry entry (a multi candidate, an EVAL'd def)
    /// keeps its own cell.
    // Cost: O(1): one registry probe, plus a `SubData` copy when it matches.
    fn with_def_routine_cell(&self, sub_val: Value, l: &LazyRoutineCode) -> Value {
        let key = crate::qualified::qualified(l.package, l.name);
        let cell = self.routines().functions.get(&key).and_then(|def| {
            def.compiled_fn()
                .is_some_and(|cf| {
                    std::sync::Arc::ptr_eq(cf, &l.cf) || cf.fingerprint == l.cf.fingerprint
                })
                .then(|| def.routine_cell().clone())
        });
        let (Some(cell), ValueView::Sub(data)) = (cell, sub_val.view()) else {
            return sub_val;
        };
        let mut new_data = (**data).clone();
        new_data.routine_cell = cell;
        Value::sub_value(crate::gc::Gc::new(new_data))
    }
}
