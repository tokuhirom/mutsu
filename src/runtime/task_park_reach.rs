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

use crate::compiled_lazy::RoutineBodySlot;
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
    /// The provisional "no"s of the walk under way (#20027).
    static PROVISIONAL: RefCell<Provisional> = RefCell::new(Provisional::default());
}

/// The code objects the walk under way already answered "no" for, though
/// not finally: the answer rests on a frame still being walked (the
/// in-progress index `low`). Without this, a later call of the same code
/// in that walk walked it again, and every frame it reached, so a call
/// graph whose cycles run through methods every class shares (Cro's, under
/// MCP's server) took exponential time, and a `start` block never began
/// (#20027). An answer is good while its frame `low` is in progress: a
/// fresh walk would meet the same in-progress frames and the same settled
/// answers. Once frame `low` is popped, the answers resting on it are
/// dropped.
#[derive(Default)]
struct Provisional {
    /// Code object -> the in-progress index its "no" rests on.
    low_of: std::collections::HashMap<usize, usize>,
    /// The code objects resting on each in-progress index.
    by_low: Vec<Vec<usize>>,
}

impl Provisional {
    // Cost: O(1).
    fn get(&self, key: usize) -> Option<usize> {
        self.low_of.get(&key).copied()
    }

    // Cost: O(1) amortized.
    fn record(&mut self, key: usize, low: usize) {
        if self.by_low.len() <= low {
            self.by_low.resize_with(low + 1, Vec::new);
        }
        self.by_low[low].push(key);
        self.low_of.insert(key, low);
    }

    /// Drop every answer resting on in-progress index `depth` or deeper.
    // Cost: O(r) amortized, r = the answers dropped.
    fn pop_to(&mut self, depth: usize) {
        while self.by_low.len() > depth {
            for key in self.by_low.pop().unwrap_or_default() {
                self.low_of.remove(&key);
            }
        }
    }
}

/// One step of the walk: whether the code reaches an `await`, and the
/// shallowest in-progress walk depth it reached through a cycle
/// (`usize::MAX` for none). A "no" that depends on a frame still being walked
/// is not final until that frame's walk ends.
struct Reach {
    reaches: bool,
    low: usize,
}

/// What the walk looks for.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Goal {
    /// An `await` a `start` task's frame could park on.
    Await,
    /// A `take` of the `gather` whose body the frame runs under.
    Take,
}

impl Goal {
    // Cost: O(1).
    fn memo(self, cc: &CompiledCode) -> &std::sync::OnceLock<bool> {
        match self {
            Goal::Await => &cc.task_park_reach,
            Goal::Take => &cc.take_reach,
        }
    }

    /// The shape bits that settle "reaches" from the frame's own ops.
    // Cost: O(1).
    fn direct(self) -> u8 {
        ParkShape::CALLS_CLOSURES
            | match self {
                Goal::Await => ParkShape::AWAITS,
                Goal::Take => ParkShape::TAKES,
            }
    }
}

/// What an op calls, as far as the walk can tell.
enum Callees {
    /// It calls no user code by name.
    None,
    Known(Vec<Arc<CompiledCode>>),
    Unknown,
}

impl Interpreter {
    /// Whether a frame running `cc` can reach an `await` it could park on:
    /// it awaits or calls a closure, or a routine it calls (by name) does.
    /// Memoized per code object once final.
    // Cost: O(1) once memoized; else O(n) over the ops of every routine the
    // walk reaches, n = their total op count (each walked once per walk).
    pub(crate) fn code_reaches_await(&self, cc: &CompiledCode) -> bool {
        if let Some(&reaches) = cc.task_park_reach.get() {
            return reaches;
        }
        self.reach_walk(cc, 0, Goal::Await).reaches
    }

    /// Whether a frame running `cc`, called under a `gather` body, can reach a
    /// `take` of that gather from a frame that can be parked.
    // Cost: as `code_reaches_await`.
    pub(crate) fn code_reaches_take(&self, cc: &CompiledCode) -> bool {
        if let Some(&reaches) = cc.take_reach.get() {
            return reaches;
        }
        self.reach_walk(cc, 0, Goal::Take).reaches
    }

    /// Whether the `gather` body `cc` calls a closure, routine or method that
    /// can reach a `take` ([`Self::code_reaches_take`]): only then does a
    /// lazy pull keep a chain of frames, which costs the body's loops the JIT.
    // Cost: O(1) once memoized; else as `code_reaches_await`.
    pub(crate) fn gather_body_calls_take(&self, cc: &CompiledCode) -> bool {
        *cc.callee_take_reach.get_or_init(|| {
            cc.ops.iter().any(|op| match self.op_callees(cc, op) {
                Callees::None => matches!(
                    op,
                    OpCode::CallOnValue { .. } | OpCode::CallOnCodeVar { .. }
                ),
                Callees::Unknown => true,
                Callees::Known(codes) => codes.iter().any(|code| self.code_reaches_take(code)),
            })
        })
    }

    /// The compiled bodies the call op `op` of `cc` may enter by name.
    // Cost: as `reach_callees` / `reach_methods`.
    fn op_callees(&self, cc: &CompiledCode, op: &OpCode) -> Callees {
        let callees = match op {
            OpCode::CallFunc { name_idx, .. } | OpCode::CallFuncNamed { name_idx, .. } => {
                let Some(name) = cc.constants.get(*name_idx as usize).and_then(Value::as_str)
                else {
                    return Callees::None;
                };
                if crate::builtin_functions::is_builtin_function(name) {
                    return Callees::None;
                }
                self.reach_callees(cc, *name_idx, name)
                    .map(|cfs| cfs.into_iter().map(|cf| Arc::clone(&cf.code)).collect())
            }
            OpCode::CallMethod { name_idx, .. } | OpCode::CallMethodMut { name_idx, .. } => {
                self.types.reach_methods(cc.const_sym(*name_idx))
            }
            _ => return Callees::None,
        };
        callees.map_or(Callees::Unknown, Callees::Known)
    }

    // Cost: see `code_reaches_await`.
    fn reach_walk(&self, cc: &CompiledCode, depth: usize, goal: Goal) -> Reach {
        const DONE: usize = usize::MAX;
        if let Some(&reaches) = goal.memo(cc).get() {
            return Reach { reaches, low: DONE };
        }
        let key = cc.ops.as_ptr() as usize;
        if let Some(low) = PROVISIONAL.with(|p| p.borrow().get(key)) {
            return Reach {
                reaches: false,
                low,
            };
        }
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
            let _ = goal.memo(cc).set(reaches);
            Reach { reaches, low: DONE }
        };
        let shape = park_shape(cc);
        if shape & goal.direct() != 0 {
            return settle(true);
        }
        if shape & (ParkShape::CALLS_ROUTINES | ParkShape::CALLS_METHODS) == 0 {
            return settle(false);
        }
        IN_PROGRESS.with(|walk| walk.borrow_mut().push(key));
        let mut low = DONE;
        let mut reaches = false;
        'ops: for op in cc.ops.iter() {
            let callees = match self.op_callees(cc, op) {
                Callees::None => continue,
                Callees::Unknown => {
                    reaches = true;
                    break;
                }
                Callees::Known(callees) => callees,
            };
            for callee in callees {
                let step = self.reach_walk(&callee, depth + 1, goal);
                low = low.min(step.low);
                if step.reaches {
                    reaches = true;
                    break 'ops;
                }
            }
        }
        IN_PROGRESS.with(|walk| walk.borrow_mut().pop());
        // Answers resting on this frame are settled or superseded with it.
        PROVISIONAL.with(|p| p.borrow_mut().pop_to(depth));
        if reaches || low >= depth {
            // A "yes" is final. So is a "no" whose cycles all lead back to
            // this frame: the walk from here has seen all of them.
            return settle(reaches);
        }
        PROVISIONAL.with(|p| p.borrow_mut().record(key, low));
        Reach {
            reaches: false,
            low,
        }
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
        if cc.lexical_routine_at(name_idx).is_some() {
            return None;
        }
        // A deferred registration has no body to walk yet (ADR-21203): its
        // callees cannot be told without registering it, which this `&self`
        // analysis cannot do.
        if self.types.routines().functions.has_pending_base(crate::symbol::Symbol::intern(
            crate::runtime::dispatch_resolve::function_key_base_name(name),
        )) {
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

impl crate::runtime::type_state::TypeState {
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
}
