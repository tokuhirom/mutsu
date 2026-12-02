//! Whether a frame can reach an `await` it could park on (ADR-19820 §5.5,
//! #19922).
//!
//! A closure or routine joins a `start` task's chain of parkable frames only
//! when an `await` below it could park, and a parkable frame runs interpreted.
//! [`body_can_park`] answers from the frame's own ops alone, so a routine that
//! calls any other routine or method counts. Here the calls are resolved and
//! followed: a routine whose callees can never reach an `await` stays out of
//! the chain and keeps the JIT. A method call follows every user method of
//! that name, on any class (its receiver is only known when it runs); a
//! builtin method has none.
//!
//! The answer only ever trades speed, never behaviour. A frame that joins
//! needlessly runs interpreted; an `await` under a frame that should have
//! joined but did not blocks its thread, as every `await` did before
//! ADR-17790. So an unknown callee counts as reaching (it keeps parking
//! where it might be needed), and a name resolves as `resolve_function` sees
//! it, without the call's arguments.
//!
//! [`body_can_park`]: crate::runtime::start_task::body_can_park

use std::cell::RefCell;
use std::sync::Arc;

use crate::opcode::{CompiledCode, CompiledFunction, OpCode};
use crate::runtime::Interpreter;
use crate::runtime::start_task::{ParkShape, park_shape};
use crate::value::Value;

/// How deep the walk follows routine calls; past it, a callee counts as
/// reaching.
const MAX_REACH_DEPTH: usize = 64;

thread_local! {
    /// The code objects the walk is inside, outermost first (their op
    /// pointers): a call back into one of them is a cycle.
    static IN_PROGRESS: RefCell<Vec<usize>> = const { RefCell::new(Vec::new()) };
}

/// One step of the walk: whether the code reaches an `await`, and the
/// shallowest in-progress walk depth it reached through a cycle
/// (`usize::MAX` for none). A "no" that depends on a frame still being walked
/// is not final until that frame's walk ends.
struct Reach {
    reaches: bool,
    low: usize,
}

impl Interpreter {
    /// Whether a frame running `cc` can reach an `await` it could park on:
    /// it awaits or calls a closure, or a routine it calls (by name) does.
    /// Memoized per code object once final.
    // Cost: O(1) once memoized; else O(n) over the ops of every routine the
    // walk reaches, n = their total op count.
    pub(crate) fn code_reaches_await(&self, cc: &CompiledCode) -> bool {
        if let Some(&reaches) = cc.task_park_reach.get() {
            return reaches;
        }
        self.reach_walk(cc, 0).reaches
    }

    // Cost: see `code_reaches_await`.
    fn reach_walk(&self, cc: &CompiledCode, depth: usize) -> Reach {
        const DONE: usize = usize::MAX;
        if let Some(&reaches) = cc.task_park_reach.get() {
            return Reach { reaches, low: DONE };
        }
        let key = cc.ops.as_ptr() as usize;
        if let Some(at) = IN_PROGRESS.with(|walk| walk.borrow().iter().position(|&k| k == key)) {
            return Reach {
                reaches: false,
                low: at,
            };
        }
        if depth >= MAX_REACH_DEPTH {
            return Reach {
                reaches: true,
                low: DONE,
            };
        }
        let settle = |reaches: bool| {
            let _ = cc.task_park_reach.set(reaches);
            Reach { reaches, low: DONE }
        };
        let shape = park_shape(cc);
        if shape & (ParkShape::AWAITS | ParkShape::CALLS_CLOSURES) != 0 {
            return settle(true);
        }
        if shape & (ParkShape::CALLS_ROUTINES | ParkShape::CALLS_METHODS) == 0 {
            return settle(false);
        }
        IN_PROGRESS.with(|walk| walk.borrow_mut().push(key));
        let mut low = DONE;
        let mut reaches = false;
        'ops: for op in cc.ops.iter() {
            let callees = match op {
                OpCode::CallFunc { name_idx, .. } | OpCode::CallFuncNamed { name_idx, .. } => {
                    let Some(name) = cc.constants.get(*name_idx as usize).and_then(Value::as_str)
                    else {
                        continue;
                    };
                    if crate::builtin_functions::is_builtin_function(name) {
                        continue;
                    }
                    self.reach_callees(cc, *name_idx, name)
                        .map(|cfs| cfs.into_iter().map(|cf| Arc::clone(&cf.code)).collect())
                }
                OpCode::CallMethod { name_idx, .. } | OpCode::CallMethodMut { name_idx, .. } => {
                    self.reach_methods(cc.const_sym(*name_idx))
                }
                _ => continue,
            };
            let Some(callees) = callees else {
                reaches = true;
                break;
            };
            for callee in callees {
                let step = self.reach_walk(&callee, depth + 1);
                low = low.min(step.low);
                if step.reaches {
                    reaches = true;
                    break 'ops;
                }
            }
        }
        IN_PROGRESS.with(|walk| walk.borrow_mut().pop());
        if reaches || low >= depth {
            // A "yes" is final. So is a "no" whose cycles all lead back to
            // this frame: the walk from here has seen all of them.
            return settle(reaches);
        }
        Reach {
            reaches: false,
            low,
        }
    }

    /// The compiled bodies of every user method named `name`, on any class:
    /// a method call's receiver is only known when it runs. `None` when one
    /// of them has no compiled body. A name no user class declares (a
    /// builtin method) has none.
    // Cost: O(o), o = owners in the method index.
    fn reach_methods(&self, name: crate::symbol::Symbol) -> Option<Vec<Arc<CompiledCode>>> {
        let registry = self.registry();
        let mut bodies = Vec::new();
        for (owner, names) in registry.owner_method_names.iter() {
            if !names.contains(&name) {
                continue;
            }
            let key = crate::runtime::registry::MethodEntryKey {
                owner: *owner,
                name,
            };
            let Some(entry) = registry.method_entries.get(&key) else {
                continue;
            };
            for def in entry.user_candidates.iter() {
                bodies.push(Arc::clone(def.compiled_code.as_ref()?));
            }
        }
        Some(bodies)
    }

    /// The compiled routines a call of `name` (constant `name_idx` of `cc`)
    /// may run, or `None` when they cannot be told: a frame-lexical routine,
    /// a name that resolves to nothing compiled yet.
    // Cost: O(c), c = the name's multi candidates (one registry probe each).
    fn reach_callees(
        &self,
        cc: &CompiledCode,
        name_idx: u32,
        name: &str,
    ) -> Option<Vec<Arc<CompiledFunction>>> {
        if cc.lexical_routine(cc.const_sym(name_idx)).is_some() {
            return None;
        }
        let candidates = self.resolve_all_multi_candidates(name);
        if !candidates.is_empty() {
            return candidates
                .iter()
                .map(|def| def.compiled_fn().cloned())
                .collect();
        }
        let def = self.resolve_function(name)?;
        Some(vec![def.compiled_fn()?.clone()])
    }
}
