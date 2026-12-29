//! A bare block that reads its implicit `$_`, called with one argument
//! (`my &f = { $_ + 1 }; f(1)`): the light closure call runs the twin of its
//! body that holds the topic in a slot
//! (`CompiledCode::derive_topic_param_code`), as a `.map` loop does.

use super::*;
use crate::light_closure_shape::LightClosureShape;
use crate::value::SubData;

/// The topic-in-a-slot twin of the block `data`, whose body is `own`, when
/// the body cannot tell the argument's container from its value.
// Cost: O(1); the block's first question adds a scan and a copy of its body.
pub(super) fn topic_twin<'c>(
    data: &SubData,
    own: &'c CompiledCode,
) -> Option<&'c Arc<CompiledCode>> {
    topic_twin_of(&data.body, own)
}

/// [`topic_twin`] of a block that has not been made: its statements and code.
// Cost: as `topic_twin`.
fn topic_twin_of<'c>(body: &[Stmt], own: &'c CompiledCode) -> Option<&'c Arc<CompiledCode>> {
    own.topic_param_code
        .get_or_init(|| {
            crate::compiler::for_topic_alias::topic_alias_unobservable(body)
                .then(|| own.derive_topic_param_code())
                .flatten()
        })
        .as_ref()
}

/// [`topic_twin`] for a block that ends in a subscript of its topic
/// (`{ $_[0] }`). Its caller hands it only list and hash topics.
// Cost: as `topic_twin`.
pub(super) fn topic_element_twin<'c>(
    data: &SubData,
    own: &'c CompiledCode,
) -> Option<&'c Arc<CompiledCode>> {
    own.topic_element_code
        .get_or_init(|| {
            crate::compiler::for_topic_alias::element_tail_topic_unobservable(&data.body)
                .then(|| own.derive_topic_element_code())
                .flatten()
        })
        .as_ref()
}

/// The twin of `own`, a block that ends in a Pair (`{ $_ => 1 }`), for a reader
/// that copies the Pair's value and drops the Pair. Not kept: the caller is a
/// compiled body, which holds on to it.
// Cost: O(n), n = the block's ops and AST nodes.
pub(super) fn topic_pair_twin(body: &[Stmt], own: &CompiledCode) -> Option<Arc<CompiledCode>> {
    crate::compiler::for_topic_alias::copied_pair_topic_unobservable(body)
        .then(|| own.derive_copied_topic_code())
        .flatten()
}

/// The twin of `own`, a block that may end in its topic (`{ $_ > 1 ?? $_ !! 0 }`),
/// for a caller that hands it plain scalars, copies its results and runs no user
/// code from it: a built-in method or function of a copy (`{ .chars }`,
/// `{ sqrt($_) }`) answers as one of the variable does. Not kept, as
/// [`topic_pair_twin`].
// Cost: O(n), n = the block's ops and AST nodes.
pub(super) fn topic_copy_twin(body: &[Stmt], own: &CompiledCode) -> Option<Arc<CompiledCode>> {
    crate::compiler::for_topic_alias::copied_topic_unobservable(body)
        .then(|| own.derive_copied_topic_code())
        .flatten()
}

/// [`topic_twin`] for a block that puts its topic in a list literal
/// (`{ ($_, $k) }`), whose shape says so (`LightClosureShape::lists_topic`).
// Cost: as `topic_twin`.
pub(super) fn topic_list_twin<'c>(
    data: &SubData,
    own: &'c CompiledCode,
) -> Option<&'c Arc<CompiledCode>> {
    own.topic_list_code
        .get_or_init(|| {
            crate::compiler::for_topic_alias::topic_lists_unobservable(&data.body)
                .then(|| own.derive_topic_call_code())
                .flatten()
        })
        .as_ref()
}

/// Whether `$_` of a call may be `arg` for a body that puts its topic in a
/// list: a plain item with no container, which the list holds as it is. The
/// container of a variable or an element would have to be handed over, and a
/// Seq goes into the list unread.
// Cost: O(1).
pub(super) fn topic_has_no_container(arg: &Value) -> bool {
    !(arg.is_varref()
        || arg.is_container_ref()
        || matches!(arg.view(), ValueView::Seq(_) | ValueView::LazyList(_)))
}

/// Whether an argument of `data` becomes its `$_`: a bare block without
/// placeholders. A pointy block names its parameters, or has none.
// Cost: O(1).
pub(super) fn takes_topic(data: &SubData, own: &CompiledCode) -> bool {
    data.is_bare_block
        && !own.is_pointy_block
        && !own.is_whatever_code
        && crate::runtime::resolution_map_grep::implicit_topic_block(data)
}

/// The code a light call of `data`, which [`takes_topic`], runs with one
/// argument.
// Cost: O(1) after the block's first call.
pub(super) fn topic_call_code(data: &SubData, own: &CompiledCode) -> Option<Arc<CompiledCode>> {
    // A user operator is handed the variable, and may write it.
    if crate::vm::vm_jit::USER_INFIX_DECLS.load(std::sync::atomic::Ordering::Relaxed) != 0 {
        return None;
    }
    let twin = match topic_twin(data, own) {
        Some(twin) => twin,
        None => match own.topic_call_code.get_or_init(|| {
            (crate::compiler::for_topic_alias::topic_methods_unobservable(&data.body)
                || crate::compiler::for_topic_alias::topic_calls_unobservable(&data.body))
            .then(|| own.derive_topic_call_code())
            .flatten()
        }) {
            Some(twin) => twin,
            None => topic_list_twin(data, own)?,
        },
    };
    twin.light_closure_shape
        .get_or_init(|| LightClosureShape::of(twin))
        .as_ref()?;
    Some(twin.clone())
}

/// Whether a callee may look for the topic of a block held in a slot: one that
/// is found by name, or that reads this frame's names. The call's env tier
/// holds it as `$_`.
// Cost: O(1).
pub(super) fn callee_may_name_topic(shape: &LightClosureShape) -> bool {
    shape.topic_param && (shape.uses_capture_env() || !shape.lexical_calls.is_empty())
}

/// Whether an argument is one item: a call hands it on the same way out of a
/// variable and as a value. A list is spread or not by where it comes from.
// Cost: O(1).
fn is_one_item(arg: &Value) -> bool {
    matches!(
        arg.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Num(_)
            | ValueView::Str(_)
            | ValueView::Bool(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::BigRat(..)
            | ValueView::Complex(..)
            | ValueView::Instance { .. }
            | ValueView::Sub(_)
    )
}

impl Interpreter {
    /// Whether the body `cc` of a block does the same with `arg`'s value as
    /// with its variable: no callee binds the variable, and no read of the
    /// topic comes after what may have written it. `has_variable`: the call
    /// site names the argument's variable.
    // Cost: O(t), t = the body's calls with the topic as an argument, one
    // signature lookup each.
    pub(super) fn topic_value_serves(
        &mut self,
        cc: &CompiledCode,
        shape: &LightClosureShape,
        arg: &Value,
        has_variable: bool,
    ) -> bool {
        use crate::light_closure_topic::TopicCallee;
        if shape.topic_read_after_effect && (has_variable || !topic_has_no_container(arg)) {
            return false;
        }
        if shape.topic_args.is_empty() {
            return true;
        }
        let one_item = if arg.is_varref() || arg.is_container_ref() {
            is_one_item(&arg.unwrap_varref().deref_container())
        } else {
            is_one_item(arg)
        };
        one_item
            && shape.topic_args.iter().all(|topic| {
                let name = cc.const_sym(topic.name_idx);
                match topic.callee {
                    TopicCallee::Routine { builtin } => {
                        if let Some(def) = self.frame_lexical_call_def(cc, topic.name_idx) {
                            return !crate::runtime::rw_arg_container::routine_binds_container_at(
                                def,
                                topic.positional as usize,
                            );
                        }
                        match self.registered_routine_binds_container_at_sym(
                            name.as_str(),
                            name,
                            topic.positional as usize,
                        ) {
                            Some(binds) => !binds,
                            None => builtin,
                        }
                    }
                    TopicCallee::Method { builtin } => {
                        let registry = self.types.registry();
                        !registry.container_binding_method_names.contains(&name)
                            && (builtin
                                || name != crate::symbol::wk::new_method()
                                    && registry.user_method_names.contains(&name))
                    }
                }
            })
    }
}
