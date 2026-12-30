//! `my @x = @a.map(-> $v { ... })`, `my @x = @a.kv.map(-> $k, $v { ... })`,
//! the same with `.grep` or `.sort`, and either followed by `.sum`, `.elems`, `.max`,
//! `.min` or `.join(...)`, or by another of these calls, or under a `[+]`, a `[*]` or a `so`, and the one element
//! of a `.first`, `.max` or `.min` with a block, in the specializing tier (ADR-22989).
//! List methods without a block (`.sort`, `.keys`: `vm_spec_map_list`) may be among
//! the calls, or all of them.
//!
//! The assignment, or the method that follows, consumes the whole list at
//! once, so when the block is pure nothing can see the block value, the `.kv`
//! Seq or the `.map` Seq the frame makes on the way: the tier runs the block's
//! own compiled body per element and stores or folds the results. A
//! `{ ... $_ ... }` block runs as its topic-in-a-slot twin, as the `.map` loop
//! runs it. The block's captures are the running body's
//! variables, or attributes of its receiver ([`MapCapture`]). Anything else, a block that is not compiled
//! yet included, leaves the statement to the frame, which starts it over:
//! the block had no effect.

use super::vm_spec_body::{MAX_SPEC_BAIL_STREAK, MAX_SPEC_LOCALS, SOp};
use super::vm_spec_body_shape::local_index;
use super::vm_spec_exec::{RunEnd, SpecRun, spec_upvalue};
use super::vm_spec_loop_source::{array_item, loop_item, plain_array_source};
use super::vm_spec_map_capture::{MapCapture, map_captures};
use super::vm_spec_map_key::{MapVerb, by_key, plain_key};
use super::vm_spec_map_list::ListStep;
use super::vm_spec_map_shape::{
    MapEnd, after_containerize, item_end, map_block, map_end, map_value, pair_block, plain_call,
    reads_rows,
};
use super::vm_spec_ops::{KeyFrom, SpecBody};
use super::vm_spec_run::SpecStores;
use super::vm_spec_stack::SpecStack;
use super::*;
use std::sync::atomic::Ordering::Relaxed;

/// The most calls in one chain.
const MAX_STAGES: usize = 4;

/// One such statement or expression of a body (`SOp::MapDecl`,
/// `SOp::MapValue`).
#[derive(Debug)]
pub(super) struct SpecMap {
    /// The calls, each over the results of the one before.
    stages: Box<[Stage]>,
    /// What takes the last results.
    end: MapEnd,
}

/// One call of the chain.
#[derive(Debug)]
enum Stage {
    Block(BlockStage),
    List(ListStep),
}

impl Stage {
    // Cost: O(1).
    fn name(&self) -> Symbol {
        match self {
            Stage::Block(block) => block.verb.name(),
            Stage::List(step) => step.name(),
        }
    }
}

/// One call with a block.
#[derive(Debug)]
struct BlockStage {
    /// The block's code, or its topic twin.
    block: Arc<CompiledCode>,
    /// `.kv.map(-> $k, $v { ... })`; else `.map(-> $v { ... })`.
    kv: bool,
    /// What the block decides about the elements.
    verb: MapVerb,
    /// The block takes no value but a plain scalar: it is a `{ $_ }` or a
    /// WhateverCode, whose element could be a regex or a list to itemize.
    plain_only: bool,
    /// ... or a list, which the block only reads (`*.[0]`).
    rows: bool,
    /// What the block captures, by upvalue index.
    captures: Box<[MapCapture]>,
}

/// The statement or expression whose `.kv`, or whose block without one, is
/// body op `at`, and the number of body ops up to its last.
// Cost: O(n + u * k), n = the block's ops and AST nodes, u = its captures, k =
// the body's variables; the first question about a `{ $_ }` copies its body.
pub(super) fn map_decl_shape(
    body: &CompiledCode,
    at: usize,
    (declared, arrays, hashes): (&[u32], &[u32], &[u32]),
    frame: super::vm_spec_map_capture::CapturedFrom<'_>,
) -> Option<(SpecMap, usize)> {
    // `.kv.map(-> $k, $v { ... })` hands the block both at once.
    let kv = plain_call(body, at, 0) == Some(crate::sym!("kv"))
        && matches!(
            body.ops.get(at + 1),
            Some(OpCode::MakeAnonSubParams(..) | OpCode::MakeLambda(..))
        );
    let mut next = at + usize::from(kv);
    let mut stages: Vec<Stage> = Vec::new();
    let (end, last) = loop {
        if stages.len() == MAX_STAGES {
            return None;
        }
        if let Some(step) = ListStep::at(body, next) {
            stages.push(Stage::List(step));
            next += 1;
            match map_end(body, next, (declared, arrays, hashes)) {
                None => continue,
                Some((MapEnd::HashDecl(_), _)) => return None,
                // A list of anything else is the declaration's own to copy.
                Some((MapEnd::Decl(_), _))
                    if !stages.iter().any(|s| {
                        matches!(s, Stage::Block(_))
                            || matches!(s, Stage::List(step) if step.compares())
                    }) =>
                {
                    return None;
                }
                Some(end) => break end,
            }
        }
        let arity = 1 + usize::from(kv && stages.is_empty());
        let (block, pairs) = match map_block(body, next, arity) {
            Some(block) => (block, false),
            None if arity == 1 => (pair_block(body, next)?, true),
            None => return None,
        };
        let call = after_containerize(body, next + 1);
        let verb =
            MapVerb::of(plain_call(body, call, 1)?).filter(|v| arity == 1 || *v == MapVerb::Map)?;
        next = call + 1;
        stages.push(Stage::Block(BlockStage {
            plain_only: block.is_topic_param_code() || block.is_whatever_code,
            rows: arity == 1 && verb == MapVerb::Map && reads_rows(&block),
            captures: map_captures((body, &block), declared, frame)?,
            block,
            kv: arity == 2,
            verb,
        }));
        if pairs {
            break map_end(body, next, (declared, arrays, hashes))
                .filter(|end| verb == MapVerb::Map && matches!(end.0, MapEnd::HashDecl(_)))?;
        }
        if verb.picks_one() {
            break (item_end(body, next)?, call);
        }
        if let Some(end) = map_end(body, next, (declared, arrays, hashes)) {
            // The elements themselves are no Pairs.
            if matches!(end.0, MapEnd::HashDecl(_)) && verb != MapVerb::Map {
                return None;
            }
            break end;
        }
    };
    let stages = stages.into_boxed_slice();
    Some((SpecMap { stages, end }, last + 1 - at))
}

/// The compiled op of a fused subscript of a captured variable; `params`
/// leading slots of the closure are its parameters.
// Cost: O(k), k = declared locals.
pub(super) fn upvalue_index_op(op: &OpCode, declared: &[u32], params: usize) -> Option<SOp> {
    use crate::opcode::UpvalueKey;
    let i = |index: &u32| u16::try_from(*index).ok();
    Some(match op {
        OpCode::KeyUpvalueAt { index, key, .. } => SOp::KeyUpvalue {
            i: i(index)?,
            key: match key {
                UpvalueKey::Const(c) => KeyFrom::Const(u16::try_from(*c).ok()?),
                UpvalueKey::Local(slot) => match local_index(declared, *slot) {
                    Some(k) => KeyFrom::Local(k),
                    None if (*slot as usize) < params => KeyFrom::Param(u8::try_from(*slot).ok()?),
                    None => return None,
                },
            },
        },
        OpCode::IndexUpvalue { index, .. } => SOp::IndexUpvalue {
            i: i(index)?,
            positional: true,
        },
        OpCode::KeyUpvalue { index, .. } => SOp::IndexUpvalue {
            i: i(index)?,
            positional: false,
        },
        _ => return None,
    })
}

/// The most numbers of a Range the tier makes a list of.
const MAX_SPAN: i64 = 1 << 16;

/// The numbers of a Range of Ints with both ends, at most [`MAX_SPAN`].
// Cost: O(n), n = the numbers.
fn span_numbers(list: &Value) -> Option<Vec<Value>> {
    let (first, end) = match list.view() {
        ValueView::Range(a, b) => (a, b.checked_add(1)?),
        ValueView::RangeExcl(a, b) => (a, b),
        ValueView::RangeExclStart(a, b) => (a.checked_add(1)?, b.checked_add(1)?),
        ValueView::RangeExclBoth(a, b) => (a.checked_add(1)?, b),
        _ => return None,
    };
    (end.checked_sub(first)? <= MAX_SPAN).then(|| (first..end).map(Value::int).collect())
}

impl SpecMap {
    // Cost: O(1).
    pub(super) fn end(&self) -> MapEnd {
        self.end
    }
}

impl SpecBody {
    /// Whether the body has nothing to undo and needs no frame of its own.
    // Cost: O(1).
    fn runs_as_map_block(&self) -> bool {
        self.leaf
            && !self.calls()
            && !self.stores
            && self.kind_memos.is_empty()
            && !self.disabled.load(Relaxed)
    }
}

impl Interpreter {
    /// `op`, a `KeyUpvalue` or an `IndexUpvalue`: the frame reads the
    /// variable, then indexes it as `Index` does.
    // Cost: O(1) expected.
    pub(super) fn spec_upvalue_index(
        &self,
        run: &SpecRun<'_>,
        op: SOp,
        stack: &mut SpecStack,
        locals: &[Value; MAX_SPEC_LOCALS],
    ) -> Option<()> {
        match op {
            SOp::KeyUpvalue { i, key } => {
                let key = match key {
                    KeyFrom::Local(k) => locals.get(usize::from(k))?,
                    KeyFrom::Param(p) => run.args.get(usize::from(p))?,
                    KeyFrom::Const(c) => run.body.constants.get(usize::from(c))?,
                };
                let v = self.spec_upvalue_element(run, i, key, false)?;
                stack.push(v)
            }
            SOp::IndexUpvalue { i, positional } => {
                let v = self.spec_upvalue_element(run, i, stack.peek(0)?, positional)?;
                stack.set_top(v)
            }
            _ => None,
        }
    }

    // Cost: O(1) expected.
    fn spec_upvalue_element(
        &self,
        run: &SpecRun<'_>,
        i: u16,
        index: &Value,
        positional: bool,
    ) -> Option<Value> {
        let target = spec_upvalue(run, i)?;
        match self.spec_index(&target, index, positional) {
            None if !positional => self.spec_index_cell_key(&target, index, true),
            v => v,
        }
    }

    /// `SOp::MapDecl` and `SOp::MapValue`: the blocks of `run.spec.maps[m]` over
    /// the list on top of `stack`, into the declared Array, or folded into a
    /// value that replaces the list. `None`, with nothing changed, when the
    /// frame has to run the statement.
    // Cost: O(e * n), e = elements, n = the block's ops.
    pub(super) fn spec_map_decl(
        &mut self,
        run: &SpecRun<'_>,
        m: u8,
        stack: &mut SpecStack,
        (locals, stores): (&mut [Value; MAX_SPEC_LOCALS], &SpecStores),
    ) -> Option<()> {
        let map = run.spec.maps.get(usize::from(m))?;
        let list = stack.peek(0)?;
        let (first, rest) = map.stages.split_first()?;
        // `(1 ..^ $n).map({ ... })`: the numbers themselves.
        let numbers = match first {
            Stage::Block(BlockStage { kv: false, .. }) => span_numbers(list),
            _ => None,
        };
        let takes = match first {
            Stage::Block(_) => numbers.is_some() || plain_array_source(list),
            Stage::List(step) => step.takes(list),
        };
        if !takes || !self.list_map_is_builtin(list, map) {
            return None;
        }
        // The block runs over a copy once another thread may restructure the
        // list: no stripe is held while it runs (ADR-0068).
        let snapshot = crate::value::container_read::shared_snapshot(list);
        let source = snapshot.as_ref().unwrap_or(list);
        let name = match map.end {
            MapEnd::Decl(k) => Some(self.spec_array_decl_name(run, k)?),
            _ => None,
        };
        let pairs = |after: usize| after == 0 && matches!(map.end, MapEnd::HashDecl(_));
        let mut out = match first {
            Stage::List(step) => step.run(source)?,
            Stage::Block(block) if let Some(numbers) = &numbers => {
                self.run_map_stage(run, block, numbers, pairs(rest.len()), (locals, stores))?
            }
            Stage::Block(block) => {
                let ValueView::Array(items, _) = source.view() else {
                    return None;
                };
                self.run_map_stage(run, block, &items, pairs(rest.len()), (locals, stores))?
            }
        };
        for (i, stage) in rest.iter().enumerate() {
            out = match stage {
                Stage::List(step) => step.run(&Value::real_array(out))?,
                Stage::Block(block) => {
                    let pairs = pairs(rest.len() - 1 - i);
                    self.run_map_stage(run, block, &out, pairs, (locals, stores))?
                }
            };
        }
        if let (MapEnd::Decl(k), Some(name)) = (map.end, name) {
            let mut array = Value::real_array(out);
            array.stamp_descriptor_name(name);
            stack.pop()?;
            *locals.get_mut(usize::from(k))? = array;
            return Some(());
        }
        if let MapEnd::HashDecl(k) = map.end {
            let hash = self.spec_hash_of_pairs(run, k, out)?;
            stack.pop()?;
            *locals.get_mut(usize::from(k))? = hash;
            return Some(());
        }
        let value = map_value(run.body, map.end, out)?;
        stack.set_top(value)
    }

    /// What the block of `stage` makes of `items`: Pairs for a hash with
    /// `pairs`, else plain scalars or some of `items`.
    // Cost: O(e * n), e = `items`, n = the block's ops.
    fn run_map_stage(
        &mut self,
        run: &SpecRun<'_>,
        stage: &BlockStage,
        items: &[Value],
        pairs: bool,
        (locals, stores): (&[Value; MAX_SPEC_LOCALS], &SpecStores),
    ) -> Option<Vec<Value>> {
        let cc = &stage.block;
        // The arguments of the block for element `i`.
        let pair = |i: usize, item: &Value| -> Option<[Value; 2]> {
            if stage.rows && !item.is_inert_scalar_store_payload() {
                return Some([Value::NIL, array_item(item, true)?]);
            }
            let v = loop_item(item).filter(|v| !v.is_nil()).filter(|v| {
                !(stage.plain_only || stage.verb != MapVerb::Map)
                    || v.is_inert_scalar_store_payload()
            })?;
            Some([Value::int(i64::try_from(i).ok()?), v])
        };
        let skip = usize::from(!stage.kv);
        // The `.map` loop runs a small block without the light closure call,
        // so nothing else may have made the block's entry.
        let package = self.current_package_sym();
        let known = self.closure_spec_entry(cc, package, 2 - skip);
        let entry = known.entry()?;
        if !self.spec_process_gates_ok(&entry.atomic_names) {
            return None;
        }
        let which = stage.verb.name();
        let upvalues = stage
            .captures
            .iter()
            .map(|c| c.value(self, (run, stores, locals)).map(Some))
            .collect::<Option<Vec<Option<Value>>>>()?;
        let mut out = Vec::with_capacity(match stage.verb {
            MapVerb::First => 1,
            _ => items.len(),
        });
        let mut keys = Vec::new();
        for (i, item) in items.iter().enumerate() {
            let pair = pair(i, item)?;
            let args = &pair[skip..];
            let block = entry.compiled(cc, args, which)?;
            if !block.runs_as_map_block() {
                return None;
            }
            let element = SpecRun {
                held_back: run.held_back || stores.len > 0,
                spec: block,
                target: entry.target(),
                cc,
                body: cc,
                fns: None,
                receiver: &Value::NIL,
                args,
                upvalues: &upvalues,
                frame: None,
                light: None,
            };
            crate::vm::vm_poll::poll(crate::gc::SafepointKind::Backedge, 0);
            match self.run_spec_body(&element, &mut SpecStores::new()) {
                RunEnd::Value(v) => {
                    // (A block that returns its parameter returns it in a
                    // Scalar, which the array's element does not keep.)
                    let v = v.into_deref();
                    if stage.verb.has_keys() {
                        plain_key(&v).then_some(())?;
                        keys.push(v);
                        out.push(args.first()?.clone());
                    } else if stage.verb != MapVerb::Map {
                        // (Any other verdict is the loop's to judge.)
                        if v.as_bool()? {
                            out.push(args.first()?.clone());
                            if stage.verb == MapVerb::First {
                                break;
                            }
                        }
                    } else {
                        let fits = match pairs {
                            true => matches!(v.view(), ValueView::ValuePair(..)),
                            false => v.is_inert_scalar_store_payload() && !v.is_nil(),
                        };
                        if !fits {
                            return None;
                        }
                        out.push(v);
                    }
                }
                // The frame's own run of the block meets whatever this one
                // met, an error included.
                RunEnd::Bail | RunEnd::Stop(_) | RunEnd::Err(_) => {
                    if !super::vm_spec_tier::spec_stress()
                        && block.bail_streak.fetch_add(1, Relaxed) + 1 >= MAX_SPEC_BAIL_STREAK
                    {
                        block.disabled.store(true, Relaxed);
                    }
                    return None;
                }
            }
            block.bail_streak.store(0, Relaxed);
        }
        if stage.verb.has_keys() {
            return by_key(stage.verb, keys, out);
        }
        Some(out)
    }

    /// Whether the methods that `map` calls on `list`, and on the Seqs made
    /// from it, are the built-in ones.
    // Cost: O(1) expected (memoized per type and method).
    fn list_map_is_builtin(&mut self, list: &Value, map: &SpecMap) -> bool {
        let kv = matches!(
            map.stages.first(),
            Some(Stage::Block(BlockStage { kv: true, .. }))
        );
        // `.List` answers a List, whose methods may differ from the Seq's.
        let listed = map
            .stages
            .iter()
            .any(|stage| matches!(stage, Stage::List(_)));
        let mut names = kv
            .then(|| crate::sym!("kv"))
            .into_iter()
            .chain(map.stages.iter().map(Stage::name))
            .chain(map.end.method());
        let first = names.next();
        if self.types.wrap_chains_may_reach(list)
            || first.is_none_or(|first| self.native_lever_a_user_override_sym(list, first))
        {
            return false;
        }
        let mut names = names.peekable();
        if names.peek().is_none() {
            return true;
        }
        let seq = Value::seq(Vec::new());
        let list = listed.then(|| Value::array(Vec::new()));
        let made = || std::iter::once(&seq).chain(&list);
        !made().any(|v| self.types.wrap_chains_may_reach(v))
            && !names.any(|name| made().any(|v| self.native_lever_a_user_override_sym(v, name)))
    }
}
