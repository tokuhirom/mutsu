//! The per-element call of a `.map`/`.grep` block as a light closure call
//! (ADR-23196 C2).
//!
//! The inline loops bind each element into the consuming frame's env by name
//! and run the block's body there, which a body that reads only its own
//! parameters cannot observe. Such a block runs as a light closure call
//! instead, and so, once its feedback settles, in the specializing tier.
//!
//! The loops have already switched to the block's compilation unit, package
//! and pragmas, so an element pays only for the call itself.

use super::*;
use crate::light_closure_shape::LightClosureShape;
use crate::map_grep_plan_data::LightPull;
use crate::value::SubData;

/// A loop's block, while its elements go through the light call.
pub(crate) struct LightItemBlock {
    data: crate::gc::Gc<SubData>,
    cc: Arc<CompiledCode>,
    fns: Arc<CompiledFns>,
    /// Cleared by the first element the call does not take: what declines one
    /// element (its kind, a name the body needs) mostly declines them all.
    live: bool,
    /// The block is a topic-in-a-slot twin: an element binds as `$_` does,
    /// by its plain value.
    topic: bool,
    /// The twin ends in a subscript of the topic, whose container only a list
    /// or hash topic shares with its copy.
    topic_element: bool,
    /// The twin puts the topic in a list, which wants the element's container.
    lists_topic: bool,
    /// Only a call without a frame (`vm_cell_leaf`) is cheaper than the loop's
    /// own run of this body.
    leaf_only: bool,
}

impl LightItemBlock {
    /// Bind the block's topic to `element`, an array and an index into it,
    /// before the element's call: a list the block makes of its topic holds
    /// that element's container.
    // Cost: O(1).
    pub(super) fn bind_element(
        &self,
        topic: &mut crate::runtime::topic_state::TopicState,
        element: Option<(&Value, usize)>,
    ) {
        if self.lists_topic {
            topic.set_topic_element(element, &self.cc);
        }
    }

    /// The block of a `.map` callback `data` that an earlier pull ran as
    /// `body`.
    // Cost: O(1).
    pub(super) fn of_pull(data: crate::gc::Gc<SubData>, body: LightPull) -> Self {
        LightItemBlock {
            data,
            cc: body.cc,
            fns: body.fns,
            live: true,
            topic: body.topic,
            topic_element: body.topic_element,
            lists_topic: body.lists_topic,
            leaf_only: body.leaf_only,
        }
    }

    /// What the next one-element pull needs of the block, unless a call was
    /// declined.
    // Cost: O(1).
    pub(super) fn into_pull(self) -> Option<LightPull> {
        self.live.then_some(LightPull {
            cc: self.cc,
            fns: self.fns,
            topic: self.topic,
            topic_element: self.topic_element,
            lists_topic: self.lists_topic,
            leaf_only: self.leaf_only,
        })
    }

    /// Whether the light call has taken every element so far.
    // Cost: O(1).
    pub(super) fn is_live(&self) -> bool {
        self.live
    }

    /// Whether the block's value is its topic's container.
    // Cost: O(1).
    pub(super) fn answers_topic(&self) -> bool {
        matches!(self.cc.light_closure_shape.get(), Some(Some(shape)) if shape.answers_topic)
    }

    /// Whether [`Self::bind_element`] has anything to bind.
    // Cost: O(1).
    pub(super) fn lists_topic(&self) -> bool {
        self.lists_topic
    }
}

/// Whether the value a subscript pushed just before `next` is an operand of a
/// later op of the same branch (`@c[$i] * f()`), never the branch's value.
// Cost: O(1).
fn is_operand_before(next: Option<&OpCode>) -> bool {
    matches!(
        next,
        Some(
            OpCode::LoadConst(_)
                | OpCode::JumpIfFalse(_)
                | OpCode::GetLocal(_)
                | OpCode::GetUpvalue { .. }
                | OpCode::Add
                | OpCode::Sub
                | OpCode::Mul
                | OpCode::Div
                | OpCode::NumEq
                | OpCode::NumNe
                | OpCode::NumLt
                | OpCode::NumLe
                | OpCode::NumGt
                | OpCode::NumGe
        )
    )
}

/// The argument the element `item` is to the parameter `at` of the block `data`: its value when the
/// element is a cell and every parameter takes the value alone. An aggregate
/// in a cell keeps it, which itemizes it, unless the parameter takes it apart.
// Cost: O(p), p = the block's parameters and their traits.
fn element_value(data: &SubData, at: usize, item: &Value) -> Value {
    if !item.is_container_ref()
        || data
            .param_defs
            .iter()
            .any(|pd| pd.traits.iter().any(|t| t == "rw" || t == "raw"))
        || super::vm_closure_light_terms::is_container_term(data, at)
    {
        return item.clone();
    }
    let value = crate::runtime::resolution_map_grep::unobservable_topic(item);
    if value.needs_element_itemization() && data.param_name_syms().light_parts_params.is_none() {
        return item.clone();
    }
    value
}

impl Interpreter {
    /// The door of a built-in that calls the block it was handed
    /// (`@a.max({ .value })`, `call_sub_value`): the value of the call, or
    /// `None` with nothing changed when the ordinary call has to run it.
    // Cost: as `try_value_call_closure_light`, plus O(a) to lay the a
    // arguments on the stack.
    pub(crate) fn try_native_call_closure_light(
        &mut self,
        callee: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        #[cfg(feature = "jit")]
        if let Some(value) = self.try_cell_leaf_value(callee, args) {
            self.dispatch.value_call_bare_args = Default::default();
            return Some(Ok(value));
        }
        self.try_native_call_closure_light_container(callee, args)
            .map(|result| result.map(|value| value.deref_container()))
    }

    /// [`Self::try_native_call_closure_light`] for a built-in that hands on
    /// the container the block's tail denotes (`my $r := @a.reduce({ ...; $x })`).
    // Cost: as `try_native_call_closure_light`.
    pub(crate) fn try_native_call_closure_light_container(
        &mut self,
        callee: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let ValueView::Sub(data) = callee.view() else {
            return None;
        };
        let (data, cc) = super::vm_closure_light_call::light_closure_of(&data, args)?;
        if cc.is_routine
            // Only the built-in knows whose element it hands over.
            || cc
                .light_closure_shape
                .get()
                .is_some_and(|shape| shape.as_ref().is_some_and(|s| s.lists_topic))
            || self.dispatch.wrap_skip_once.is_some()
            // What the call site knew about its arguments (`BareArgs`) is of
            // the built-in's own call, and what container each is nobody does.
            || data
                .param_name_syms()
                .light_slurpy_params
                .as_ref()
                .is_some_and(|slurpy| {
                    !slurpy.capture
                        || !cc.light_closure_shape.get().is_some_and(|shape| {
                            shape.as_ref().is_some_and(|s| s.computes_with_capture)
                        })
                })
        {
            return None;
        }
        let bare = std::mem::take(&mut self.dispatch.value_call_bare_args);
        let fns = data.compiled_fns.clone().unwrap_or_default();
        let start = self.stack.len();
        // A Pair is an element here, no named argument.
        self.stack.extend(args.iter().enumerate().map(|(at, arg)| {
            crate::runtime::utils::pair_as_positional(&element_value(&data, at, arg))
        }));
        let code = cc.clone();
        let out = self.call_closure_light_at(&code, data, cc, (start, start), None, &fns);
        if out.is_none() {
            self.stack.truncate(start);
            self.dispatch.value_call_bare_args = bare;
        }
        out
    }

    /// The block `data` when a loop taking `arity` elements a call may run it
    /// light. `loop_code`: the body as the loop compiled it.
    // Cost: O(s + n), s = the block's top-level statements, n = its ops.
    pub(crate) fn light_item_block(
        &self,
        data: &crate::gc::Gc<SubData>,
        loop_code: &CompiledCode,
        arity: usize,
    ) -> Option<LightItemBlock> {
        let cc = data.compiled_code.as_ref()?;
        let shape = cc
            .light_closure_shape
            .get_or_init(|| LightClosureShape::of(cc))
            .as_ref()?;
        if shape.params as usize != arity
            || shape.needs_names
            || data.is_decl_expr_thunk
            || self.has_wrap_chain(data)
            || data
                .body
                .iter()
                .any(|s| matches!(s, crate::ast::Stmt::Phaser { .. }))
            // A tail subscript hands back the element's container (#16919).
            // Only the loop's own compile marks one inside a branch.
            || loop_code
                .ops
                .iter()
                .any(|op| matches!(op, OpCode::IndexTailElem { .. }))
        {
            return None;
        }
        Some(LightItemBlock {
            data: data.clone(),
            cc: cc.clone(),
            fns: data.compiled_fns.clone().unwrap_or_default(),
            live: true,
            topic: false,
            topic_element: false,
            lists_topic: false,
            leaf_only: false,
        })
    }

    /// The block `data` for a loop that has not compiled its body
    /// (`vm_light_map_front`): a block with parameters as it is, one with an
    /// implicit topic as the twin that reads it from a slot, when it could not
    /// tell the element's container from its value. The flag: a plain `Int`
    /// element is better served by the loop's native kernel, which runs only
    /// bodies that capture nothing.
    // Cost: O(s + n), s = the block's top-level statements, n = its ops; the
    // first loop over a topic block adds a scan and a copy of its body.
    pub(crate) fn light_front_block(
        &self,
        data: &crate::gc::Gc<SubData>,
        arity: usize,
    ) -> Option<(LightItemBlock, bool)> {
        let own = data.compiled_code.as_ref()?;
        let one_topic = crate::runtime::resolution_map_grep::implicit_topic_block(data);
        let topic = one_topic && !own.is_whatever_code;
        let mut topic_element = false;
        let cc = if !topic {
            own
        } else if let Some(twin) = super::vm_closure_topic_twin::topic_twin(data, own) {
            twin
        } else if let Some(twin) = super::vm_closure_topic_twin::topic_element_twin(data, own) {
            topic_element = true;
            twin
        } else {
            super::vm_closure_topic_twin::topic_list_twin(data, own)?
        };
        let shape = cc
            .light_closure_shape
            .get_or_init(|| LightClosureShape::of(cc))
            .as_ref()?;
        // The loop's own compile hands back the container of a subscript that
        // ends a branch (`$c ?? @a[$_] !! 0`); this code reads its value.
        let mut branches = false;
        let mut subscripts = false;
        // The kernel takes no body that answers the container of a variable,
        // and the loops over an array hand it none that declares one.
        let mut no_kernel = false;
        for (at, op) in cc.ops.iter().enumerate() {
            match op {
                OpCode::WrapVarRef { .. } => no_kernel = true,
                OpCode::SetLocalDecl { .. } => no_kernel |= Self::may_be_cell_leaf(cc),
                OpCode::Jump(_) | OpCode::JumpIfFalse(_) | OpCode::JumpIfTrue(_) => branches = true,
                OpCode::Index { .. }
                | OpCode::IndexUpvalue { .. }
                | OpCode::KeyUpvalue { .. }
                | OpCode::KeyUpvalueAt { .. } => {
                    subscripts |= !is_operand_before(cc.ops.get(at + 1));
                }
                _ => {}
            }
        }
        // The loop also runs a `state` over the topic for less than a frame per
        // element costs.
        if (topic && !cc.state_locals.is_empty())
            || (branches && subscripts)
            || shape.params as usize != arity
            // The loop runs a body that needs names for less than an env tier
            // costs, but not one that makes a list of its topic, nor one that
            // needs no frame.
            || (shape.needs_names && !shape.lists_topic && !Self::may_be_cell_leaf(cc))
            || data.is_decl_expr_thunk
            || crate::runtime::resolution_map_grep::sub_declares_return(data)
            || self.has_wrap_chain(data)
            || (one_topic
                && crate::vm::vm_jit::USER_INFIX_DECLS.load(std::sync::atomic::Ordering::Relaxed)
                    != 0)
            || data
                .body
                .iter()
                .any(|s| matches!(s, crate::ast::Stmt::Phaser { .. }))
            || data
                .param_defs
                .iter()
                .any(|pd| pd.traits.iter().any(|t| t == "rw" || t == "raw"))
        {
            return None;
        }
        let leaf_only = shape.needs_names && !shape.lists_topic;
        let kernel_first =
            one_topic && shape.upvalues.is_empty() && !shape.lists_topic && !no_kernel;
        let block = LightItemBlock {
            data: data.clone(),
            cc: cc.clone(),
            fns: data.compiled_fns.clone().unwrap_or_default(),
            live: true,
            topic,
            topic_element,
            lists_topic: shape.lists_topic,
            leaf_only,
        };
        Some((block, kernel_first))
    }

    /// Call `block` on `items`, or answer `None` with nothing changed when
    /// the loop has to run its body itself. An aggregate element is left to
    /// the loop, which binds it without the item container a call gives it,
    /// and so is an element that is a cell.
    // Cost: as `try_call_closure_light`.
    #[inline]
    pub(super) fn call_light_item(
        &mut self,
        block: &mut LightItemBlock,
        items: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !block.live {
            return None;
        }
        if block.topic {
            let out = match items {
                [item] => {
                    let topic = crate::runtime::resolution_map_grep::unobservable_topic(item);
                    // A warning about an undefined topic names its owner,
                    // which only the loop knows.
                    if (block.topic_element
                        && !matches!(topic.view(), ValueView::Array(..) | ValueView::Hash(_)))
                        || topic.is_container_ref()
                        || (block.lists_topic
                            && (item.is_container_ref()
                                && self.topic_state.topic_element.is_none()
                                || !super::vm_closure_topic_twin::topic_has_no_container(&topic)))
                        || topic.is_proxy_value()
                        || topic.is_nil()
                        || topic.is_package_value()
                        // Its truth is a match against `$_`.
                        || matches!(
                            topic.view(),
                            ValueView::Regex(_) | ValueView::RegexWithAdverbs(_)
                        )
                    {
                        None
                    } else {
                        self.call_item_body(block, &[topic])
                    }
                }
                _ => None,
            };
            block.live = out.is_some();
            return out.map(|result| result.map(|v| Self::light_item_value(&block.cc, v)));
        }
        let mut values = Vec::new();
        let items = if items.iter().any(Value::is_container_ref) {
            values.extend(
                items
                    .iter()
                    .enumerate()
                    .map(|(at, item)| element_value(&block.data, at, item)),
            );
            values.as_slice()
        } else {
            items
        };
        // A destructured element is taken apart, whatever container holds it.
        let taken_apart = block.data.param_name_syms().light_parts_params.is_some();
        let out = if items.iter().enumerate().any(|(at, v)| {
            v.is_container_ref()
                && !super::vm_closure_light_terms::is_container_term(&block.data, at)
                || block.cc.is_whatever_code && v.is_package_value()
                || !taken_apart && v.needs_element_itemization()
        }) {
            None
        } else {
            self.call_item_body(block, items)
        };
        block.live = out.is_some();
        out.map(|result| result.map(|v| Self::light_item_value(&block.cc, v)))
    }

    /// The light call of `block` on the arguments `args`.
    // Cost: as `try_call_closure_light`.
    #[inline]
    fn call_item_body(
        &mut self,
        block: &LightItemBlock,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        #[cfg(feature = "jit")]
        if block.leaf_only {
            let shape = block.cc.light_closure_shape.get()?.as_ref()?;
            let answer = self.try_cell_leaf(&block.data, &block.cc, shape, (args, true))?;
            return Some(Ok(self.cell_leaf_item(&block.cc, answer)));
        }
        self.try_call_closure_light(&block.data, &block.cc, args, &block.fns, true)
    }

    /// Whether calls of the chunk `cc` may still turn out to need no frame.
    // Cost: O(1).
    fn may_be_cell_leaf(cc: &CompiledCode) -> bool {
        #[cfg(feature = "jit")]
        {
            super::vm_int_leaf::leaves_enabled()
                && match cc.jit.leaf.cell.get() {
                    Some(leaf) => leaf.as_ref().is_some_and(|leaf| leaf.is_live()),
                    None => true,
                }
        }
        #[cfg(not(feature = "jit"))]
        {
            let _ = cc;
            false
        }
    }

    /// What an element's call hands the loop: the value. A body that ends in
    /// an assignment to a captured variable (`{ $sum += $_ }`) answers the
    /// variable itself, and every element's result would be that one variable.
    // Cost: O(1) unless the call answered a container; O(k) then, k = the
    // body's opcodes.
    fn light_item_value(cc: &CompiledCode, value: Value) -> Value {
        if value.is_container_ref() && cc.answers_stored_capture() {
            value.deref_container()
        } else {
            value
        }
    }

    /// One `.map` element (or group) through `block`, its value pushed on
    /// `produced`; whether a `last` ended the map. A control exception can
    /// only come from code the block calls, and means what it means to the
    /// loop's own body run.
    // Cost: as `call_light_item`, plus the reification of a finite lazy value.
    pub(crate) fn light_map_item(
        &mut self,
        block: &mut LightItemBlock,
        items: &[Value],
        produced: &mut Vec<Value>,
    ) -> Option<Result<bool, RuntimeError>> {
        let when_matched = self.topic_state.when_matched();
        let outcome = loop {
            match self.call_light_item(block, items)? {
                Err(e) if e.is_own_redo() => {}
                outcome => break outcome,
            }
        };
        let (value, last) = match outcome {
            Ok(value) => (Some(value), false),
            Err(e) if e.is_own_next() => (e.return_value, false),
            Err(e) if e.is_own_last() => {
                self.note_map_grep_last();
                (e.return_value, true)
            }
            Err(e) if e.is_succeed() => {
                self.topic_state.set_when_matched(when_matched);
                (Some(e.return_value.unwrap_or(Value::NIL)), false)
            }
            Err(e) => return Some(Err(e)),
        };
        if let Some(value) = value {
            match self.reify_finite_pipe_value(value) {
                Ok(value) => crate::runtime::resolution_map_grep::push_map_value(produced, value),
                Err(e) => return Some(Err(e)),
            }
        }
        Some(Ok(last))
    }

    /// One `.grep` element (or group) through `block`: its predicate value,
    /// `None` for an element a `next` skipped, and whether a `last` ended the
    /// scan. See [`Self::light_map_item`].
    // Cost: as `call_light_item`, once more per `redo`.
    pub(crate) fn light_grep_item(
        &mut self,
        block: &mut LightItemBlock,
        items: &[Value],
    ) -> Option<Result<(Option<Value>, bool), RuntimeError>> {
        loop {
            let when_matched = self.topic_state.when_matched();
            return Some(match self.call_light_item(block, items)? {
                Err(e) if e.is_own_redo() => continue,
                Ok(value) => Ok((Some(value), false)),
                Err(e) if e.is_own_next() => Ok((None, false)),
                Err(e) if e.is_own_last() => {
                    self.note_map_grep_last();
                    Ok((None, true))
                }
                Err(e) if e.is_succeed() => {
                    self.topic_state.set_when_matched(when_matched);
                    Ok((Some(e.return_value.unwrap_or(Value::NIL)), false))
                }
                Err(e) => Err(e),
            });
        }
    }

    /// Record that a `last` ended the running `.map`/`.grep`.
    // Cost: O(1).
    fn note_map_grep_last(&mut self) {
        self.async_state.map_grep_last_depth =
            Some(crate::runtime::loop_handler_depth::loop_handler_depth());
    }
}
