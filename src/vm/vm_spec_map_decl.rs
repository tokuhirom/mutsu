//! `my @x = @a.map(-> $v { ... })` and `my @x = @a.kv.map(-> $k, $v { ... })`
//! in the specializing tier (ADR-22989).
//!
//! The assignment consumes the whole list at once, so when the block is pure
//! nothing can see the block value, the `.kv` Seq or the `.map` Seq the frame
//! makes on the way: the tier runs the block's own compiled body per element
//! and stores the results. The block's captures are the running body's
//! variables ([`MapCapture`]). Anything else, a block that is not compiled
//! yet included, leaves the statement to the frame, which starts it over:
//! the block had no effect.

use super::vm_method_frame_plan::{LocalInit, MethodFramePlan};
use super::vm_spec_body::{MAX_SPEC_BAIL_STREAK, MAX_SPEC_LOCALS, SOp};
use super::vm_spec_body_shape::local_index;
use super::vm_spec_exec::{RunEnd, SpecRun, spec_upvalue};
use super::vm_spec_loop_source::{loop_item, plain_array_source};
use super::vm_spec_ops::{KeyFrom, SpecBody};
use super::vm_spec_run::SpecStores;
use super::vm_spec_stack::SpecStack;
use super::vm_spec_sub::SubEntry;
use super::*;
use std::sync::atomic::Ordering::Relaxed;

/// One such declaration of a body (`SOp::MapDecl`).
#[derive(Debug)]
pub(super) struct SpecMap {
    /// The block, in the body's `closure_compiled_codes`.
    code: u32,
    /// The declared `my @`.
    k: u8,
    /// `.kv.map(-> $k, $v { ... })`; else `.map(-> $v { ... })`.
    kv: bool,
    /// What the block captures, by upvalue index.
    captures: Box<[MapCapture]>,
}

/// Where the running body holds a variable the block captures.
#[derive(Debug, Clone, Copy)]
enum MapCapture {
    /// The body's own `my`.
    Local(u8),
    /// The body's positional argument.
    Arg(u16),
}

/// The declaration whose `.kv`, or whose block without one, is body op `at`,
/// and the number of body ops up to its store.
// Cost: O(n + u * k), n = the block's ops, u = its captures, k = the body's
// variables.
pub(super) fn map_decl_shape(
    body: &CompiledCode,
    at: usize,
    (declared, arrays): (&[u32], &[u32]),
    (plan, inv_offset): (&MethodFramePlan, usize),
) -> Option<(SpecMap, usize)> {
    let kv = plain_call(body, at, 0) == Some(crate::sym!("kv"));
    let from = at + usize::from(kv);
    let (decl, code) = match body.ops.get(from)? {
        OpCode::MakeAnonSubParams(
            decl,
            Some(code),
            false,
            None,
            crate::ast::RoutineDeclarator::PointyBlock,
        )
        | OpCode::MakeLambda(decl, Some(code), false) => (decl, code),
        _ => return None,
    };
    let mut next = from + 1;
    if matches!(body.ops.get(next)?, OpCode::ContainerizePair) {
        next += 1;
    }
    if plain_call(body, next, 1) != Some(crate::sym!("map")) {
        return None;
    }
    let OpCode::SetLocalDecl {
        slot,
        typechecked: false,
        ..
    } = body.ops.get(next + 1)?
    else {
        return None;
    };
    if !arrays.contains(slot) {
        return None;
    }
    let cc = body.closure_compiled_codes.get(*code as usize)?;
    if !plain_block(body.stmt_pool.get(*decl as usize)?, cc, 1 + usize::from(kv)) {
        return None;
    }
    let captures = (0..cc.upvalue_syms.len())
        .map(|i| {
            let slot = (*cc.upvalue_parent_slots.get(i)?)?;
            if let Some(k) = local_index(declared, slot) {
                return Some(MapCapture::Local(k));
            }
            match plan.locals.get(slot as usize)? {
                LocalInit::Param(p) => (*p as usize)
                    .checked_sub(inv_offset)
                    .and_then(|p| u16::try_from(p).ok())
                    .map(MapCapture::Arg),
                _ => None,
            }
        })
        .collect::<Option<Box<[MapCapture]>>>()?;
    let map = SpecMap {
        code: *code,
        k: local_index(declared, *slot)?,
        kv,
        captures,
    };
    Some((map, next + 2 - at))
}

/// The name of the method that body op `at` calls with `arity` plain
/// positional arguments.
// Cost: O(1).
fn plain_call(body: &CompiledCode, at: usize, arity: u32) -> Option<Symbol> {
    match body.ops.get(at)? {
        OpCode::CallMethod {
            name_idx,
            arity: n,
            modifier_idx: None,
            quoted: false,
            ..
        }
        | OpCode::CallMethodMut {
            name_idx,
            arity: n,
            modifier_idx: None,
            quoted: false,
            named_spec_idx: None,
            ..
        } if *n == arity => Some(body.const_sym(*name_idx)),
        _ => None,
    }
}

/// Whether `decl`, compiled as `cc`, is a pointy block of `arity` untyped
/// `$` parameters whose body the light closure call takes and calls nothing
/// from: then only its value can show that it ran.
// Cost: O(n), n = the block's ops and statements.
fn plain_block(decl: &Stmt, cc: &CompiledCode, arity: usize) -> bool {
    let Stmt::SubDecl {
        params,
        param_defs,
        custom_traits,
        return_type: None,
        is_rw: false,
        is_raw: false,
        multi: false,
        body,
        ..
    } = decl
    else {
        return false;
    };
    let Some(shape) = cc
        .light_closure_shape
        .get_or_init(|| crate::light_closure_shape::LightClosureShape::of(cc))
        .as_ref()
    else {
        return false;
    };
    cc.is_pointy_block
        && custom_traits.is_empty()
        && params.len() == arity
        && shape.params as usize == arity
        && shape.lexical_calls.is_empty()
        && shape.named_captures.is_empty()
        && !shape.reads_self
        && shape.written_params == 0
        && shape.bare_words.is_empty()
        && shape.code_var_upvalues.is_empty()
        && shape.param_method_sites.is_empty()
        && !shape.needs_names
        && shape.deferred_slots == 0
        && !body.iter().any(|s| matches!(s, Stmt::Phaser { .. }))
        && params.iter().zip(&cc.locals).all(|(name, local)| {
            name == local && super::vm_spec_body_shape::plain_scalar_name(name)
        })
        // (`-> $x` with nothing else to say has no definition.)
        && matches!(param_defs.len(), n if n == arity || (n == 0 && arity == 1))
        && param_defs.iter().all(|pd| {
            !(pd.named
                || pd.slurpy
                || pd.double_slurpy
                || pd.is_invocant
                || pd.sigilless
                || pd.onearg
                || pd.does_target
                || pd.optional_marker)
                && !pd.declares_self_lexical()
                && !pd.is_type_only()
                && pd.type_constraint.is_none()
                && pd.type_capture.is_none()
                && pd.default.is_none()
                && pd.literal_value.is_none()
                && pd.where_constraint.is_none()
                && pd.sub_signature.is_none()
                && pd.outer_sub_signature.is_none()
                && pd.code_signature.is_none()
                && pd.shape_constraints.is_none()
                && pd.traits.is_empty()
        })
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

/// A block's body for a second set of argument kinds, compiled when the first
/// one refuses an element: a program that maps `Rat`s once and `Num`s from
/// then on runs both. A third set is the frame's.
pub(super) type SecondBody = std::sync::OnceLock<Option<Box<SpecBody>>>;

impl SubEntry {
    /// The body compiled for the kinds of `args`, compiled now when there is
    /// room for one more.
    // Cost: O(p), p = parameters; O(n) the first time for a set of kinds, n =
    // body ops.
    fn body_for_kinds(&self, cc: &CompiledCode, args: &[Value]) -> Option<&SpecBody> {
        let name = crate::sym!("map");
        let first = self.compiled(cc, args, name)?;
        if first.takes_kinds(args) {
            return Some(first);
        }
        let second = self
            .second
            .get_or_init(|| self.compile_now(cc, args, name).map(Box::new))
            .as_deref()
            .filter(|body| body.takes_kinds(args));
        if second.is_none() {
            super::vm_spec_tier::record_tuple_miss();
        }
        second
    }
}

impl SpecBody {
    /// Whether the body was compiled for the kinds of `args`.
    // Cost: O(p), p = parameters.
    fn takes_kinds(&self, args: &[Value]) -> bool {
        self.entry_tuple.len() == args.len()
            && self
                .entry_tuple
                .iter()
                .zip(args)
                .all(|(kind, arg)| crate::opcode::spec_profile::observed_kind(arg) == *kind)
    }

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

    /// `SOp::MapDecl`: the block of `run.spec.maps[m]` over the list on top of
    /// `stack`, into the declared Array. `None`, with nothing changed, when
    /// the frame has to run the statement.
    // Cost: O(e * n), e = elements, n = the block's ops.
    pub(super) fn spec_map_decl(
        &mut self,
        run: &SpecRun<'_>,
        m: u8,
        stack: &mut SpecStack,
        locals: &mut [Value; MAX_SPEC_LOCALS],
    ) -> Option<()> {
        let map = run.spec.maps.get(usize::from(m))?;
        let cc = run.body.closure_compiled_codes.get(map.code as usize)?;
        let list = stack.peek(0)?;
        if !plain_array_source(list) || !self.list_map_is_builtin(list, map.kv) {
            return None;
        }
        // The block runs over a copy once another thread may restructure the
        // list: no stripe is held while it runs (ADR-0068).
        let snapshot = crate::value::container_read::shared_snapshot(list);
        let ValueView::Array(items, _) = snapshot.as_ref().unwrap_or(list).view() else {
            return None;
        };
        // The arguments of the block for element `i`.
        let pair = |i: usize, item: &Value| -> Option<[Value; 2]> {
            let v = loop_item(item).filter(|v| !v.is_nil())?;
            Some([Value::int(i64::try_from(i).ok()?), v])
        };
        let skip = usize::from(!map.kv);
        // The `.map` loop runs a small block without the light closure call,
        // so nothing else may have made the block's entry.
        let package = self.current_package_sym();
        let known = self.closure_spec_entry(cc, package, 2 - skip);
        let entry = known.entry()?;
        if !self.spec_process_gates_ok(&entry.atomic_names) {
            return None;
        }
        let name = self.spec_array_decl_name(run, map.k)?;
        let upvalues = map
            .captures
            .iter()
            .map(|c| match *c {
                MapCapture::Local(k) => locals.get(usize::from(k)).cloned().map(Some),
                MapCapture::Arg(p) => {
                    let args = run.args.get(..=usize::from(p))?;
                    let arg = args.last()?;
                    (!args.iter().any(Value::is_string_pair_value)
                        && (arg.is_inert_scalar_store_payload()
                            || arg.as_array().is_some()
                            || arg.as_hash().is_some()))
                    .then(|| Some(arg.clone()))
                }
            })
            .collect::<Option<Vec<Option<Value>>>>()?;
        let mut out = Vec::with_capacity(items.len());
        for (i, item) in items.iter().enumerate() {
            let pair = pair(i, item)?;
            let args = &pair[skip..];
            let block = entry.body_for_kinds(cc, args)?;
            if !block.runs_as_map_block() {
                return None;
            }
            let element = SpecRun {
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
                    if !v.is_inert_scalar_store_payload() || v.is_nil() {
                        return None;
                    }
                    out.push(v);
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
        let mut array = Value::real_array(out);
        array.stamp_descriptor_name(name);
        stack.pop()?;
        *locals.get_mut(usize::from(map.k))? = array;
        Some(())
    }

    /// Whether `list.map(...)`, or (`kv`) `list.kv.map(...)`, calls the
    /// built-in methods only.
    // Cost: O(1) expected (memoized per type and method).
    fn list_map_is_builtin(&mut self, list: &Value, kv: bool) -> bool {
        let map = crate::symbol::wk::map();
        if !kv {
            return !self.types.wrap_chains_may_reach(list)
                && !self.native_lever_a_user_override_sym(list, map);
        }
        let pairs = Value::seq(Vec::new());
        !self.types.wrap_chains_may_reach(list)
            && !self.types.wrap_chains_may_reach(&pairs)
            && !self.native_lever_a_user_override_sym(list, crate::sym!("kv"))
            && !self.native_lever_a_user_override_sym(&pairs, map)
    }
}
