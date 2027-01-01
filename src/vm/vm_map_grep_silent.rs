//! Which `.map` / `.grep` callbacks cannot show when they run.
//!
//! A list method on an unread `.map` / `.grep` (`.unique`, `.kv`, `.flat`, ...)
//! runs the callback as its result is read (#24307), one element at a time,
//! which costs several times what one bulk loop does. A callback that only
//! computes a value from its argument and calls built-in methods without an
//! effect of their own prints nothing, stores nothing and counts nothing, so
//! nobody can tell the two orders apart, and the bulk loop stays.
//!
//! What the check does not see: a variable the callback reads that the program
//! changes between the call and the read, and an exception the callback throws.
//! Both show at the call for such a callback, as they did before #24307.

use super::*;
use crate::opcode::{CompiledCode, EXISTS_THEN_DELETE};
use crate::symbol::Symbol;
use crate::value::SeqBody;

/// Built-in methods whose only effect is their result.
const SILENT_METHODS: &[&str] = &[
    "Bool",
    "Int",
    "Num",
    "Numeric",
    "Rat",
    "Str",
    "abs",
    "antipairs",
    "base",
    "ceiling",
    "chars",
    "chomp",
    "chop",
    "comb",
    "contains",
    "defined",
    "elems",
    "end",
    "ends-with",
    "fc",
    "flip",
    "floor",
    "gist",
    "head",
    "index",
    "join",
    "key",
    "keys",
    "kv",
    "lc",
    "list",
    "List",
    "log",
    "max",
    "min",
    "ord",
    "ords",
    "pairs",
    "raku",
    "reverse",
    "round",
    "sign",
    "so",
    "sqrt",
    "starts-with",
    "substr",
    "succ",
    "pred",
    "sum",
    "tail",
    "tc",
    "trim",
    "truncate",
    "uc",
    "value",
    "values",
    "words",
];

/// Methods an operator, a subscript or an interpolation calls on an object.
const IMPLIED_METHODS: &[&str] = &[
    "ACCEPTS",
    "AT-KEY",
    "AT-POS",
    "Bool",
    "Bridge",
    "EXISTS-KEY",
    "EXISTS-POS",
    "FETCH",
    "Int",
    "Num",
    "Numeric",
    "Real",
    "Str",
    "Stringy",
    "WHICH",
    "defined",
    "elems",
    "iterator",
    "list",
];

/// Whether `op` only moves values about the stack and the callback's own
/// locals or computes one, given that no user operator or implied method
/// exists.
// Cost: O(1).
fn silent_op(op: &OpCode) -> bool {
    matches!(
        op,
        OpCode::GetLocal(_)
            | OpCode::SetLocalDecl { .. }
            | OpCode::SetVarDynamic { .. }
            | OpCode::GetUpvalue { .. }
            | OpCode::GetGlobal(..)
            | OpCode::LoadConst(_)
            | OpCode::LoadNil
            | OpCode::LoadTrue
            | OpCode::LoadFalse
            | OpCode::ContainerizePair
            | OpCode::WrapVarRef { .. }
            | OpCode::DerefContainer
            | OpCode::DerefResult
            | OpCode::Decont
            | OpCode::Add
            | OpCode::Sub
            | OpCode::Mul
            | OpCode::Div
            | OpCode::Mod
            | OpCode::Pow
            | OpCode::NativeIntArithmetic { .. }
            | OpCode::IntDiv
            | OpCode::IntMod
            | OpCode::Negate
            | OpCode::Not
            | OpCode::IsSlip
            | OpCode::BoolCoerce
            | OpCode::CallDefined
            | OpCode::NumCoerce
            | OpCode::StrCoerce
            | OpCode::Concat
            | OpCode::StringConcat(_)
            | OpCode::StringRepeat
            | OpCode::DivisibleBy
            | OpCode::NotDivisibleBy
            | OpCode::NumEq
            | OpCode::NumNe
            | OpCode::NumLt
            | OpCode::NumLe
            | OpCode::NumGt
            | OpCode::NumGe
            | OpCode::StrEq
            | OpCode::StrNe
            | OpCode::StrLt
            | OpCode::StrLe
            | OpCode::StrGt
            | OpCode::StrGe
            | OpCode::Spaceship
            | OpCode::Cmp
            | OpCode::Leg
            | OpCode::Eqv
            | OpCode::StrictEq
            | OpCode::Dup
            | OpCode::Pop
            | OpCode::Jump(_)
            | OpCode::JumpIfFalse(_)
            | OpCode::JumpIfTrue(_)
            | OpCode::JumpIfNotNil(_)
            | OpCode::MakePair
            | OpCode::MakeArray(_)
            | OpCode::MakeRealArray(_)
            | OpCode::MakeRealArrayNoFlatten(_)
            | OpCode::MakeRealArrayOfVar { .. }
            | OpCode::MakeHash(_)
            | OpCode::MakeListSlip(_)
            | OpCode::Index { .. }
            | OpCode::IndexTailElem { .. }
            | OpCode::IndexAutovivifyLazyTerminal { .. }
    ) || matches!(op, OpCode::ExistsIndexAdv(flags) if flags & EXISTS_THEN_DELETE == 0)
}

/// The name of the method `op` calls, when it is a plain `.name(...)` call.
// Cost: O(1).
fn called_method(code: &CompiledCode, op: &OpCode) -> Option<Symbol> {
    match op {
        OpCode::CallMethod {
            name_idx,
            modifier_idx: None,
            quoted: false,
            ..
        }
        | OpCode::CallMethodMut {
            name_idx,
            modifier_idx: None,
            quoted: false,
            ..
        } => Some(code.const_sym(*name_idx)),
        _ => None,
    }
}

/// Record on the new stage `list`, which is `method(args)`, that it reads a
/// `.map` / `.grep`; and the call itself, when the source is unread and the
/// stage runs no user code of its own (a `:as` or `:with` callback takes turns
/// with the source's).
// Cost: O(a + p), a = arguments, p = the stages below.
pub(crate) fn note_stage(list: &crate::value::LazyList, method: &str, args: &[Value]) {
    let plain = |value: &Value| matches!(value.view(), ValueView::Int(_) | ValueView::Bool(_));
    let plain_args = args.iter().all(|arg| match arg.view() {
        ValueView::Pair(_, value) => plain(value),
        _ => plain(arg),
    });
    let over_map_grep = reads_map_grep(list);
    let whole = plain_args && unread_source(list).is_some();
    if let Some(spec) = &list.lazy_pipe {
        let mut spec = spec
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        spec.over_map_grep = over_map_grep;
        if whole {
            spec.whole_call = Some((Symbol::intern(method), args.to_vec()));
        }
    }
}

/// Record on the new stage `list`, a `.grep` with the adverbs `form`, what
/// [`note_stage`] records of the others. `whole` says that either only the
/// matcher or only the callback of its source has an effect: a reader of every
/// element cannot tell one loop from taking turns.
// Cost: O(a + p), a = adverbs, p = the stages below.
pub(crate) fn note_numbered_grep(list: &crate::value::LazyList, form: &[Value], whole: bool) {
    note_source(list);
    if whole && let Some(spec) = &list.lazy_pipe {
        spec.lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .whole_call = Some((crate::sym!("grep"), form.to_vec()));
    }
}

/// Record on the new stage `list` that it reads a `.map` / `.grep`, if it does.
// Cost: O(p), p = the stages below.
pub(super) fn note_source(list: &crate::value::LazyList) {
    let over_map_grep = reads_map_grep(list);
    if let Some(spec) = &list.lazy_pipe {
        spec.lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .over_map_grep = over_map_grep;
    }
}

/// Whether the source of the stage `list` is a `.map` / `.grep`, or a stage or
/// pipe over one.
// Cost: O(p), p = the pipes between.
fn reads_map_grep(list: &crate::value::LazyList) -> bool {
    let Some(spec) = &list.lazy_pipe else {
        return false;
    };
    let source = spec
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .source
        .clone();
    if source.is_seq_value() {
        return matches!(source.view(), ValueView::Seq(body) if body.is_map_grep_or_stage());
    }
    matches!(source.view(), ValueView::LazyList(pipe)
        if !pipe.is_genuinely_lazy() && reads_map_grep(&pipe))
}

/// Whether `.flat` of `value` runs no code: a number, a string, or a list of
/// such values. Anything else (a Seq, an object with an `iterator`) is
/// flattened by the stage, as it is pulled.
// Cost: O(n), n = nested elements.
pub(super) fn flattens_plainly(value: &Value) -> bool {
    let value = value.deref_container();
    match value.view() {
        ValueView::Int(_)
        | ValueView::Str(_)
        | ValueView::Num(_)
        | ValueView::Rat(..)
        | ValueView::Bool(_)
        | ValueView::Pair(..) => true,
        ValueView::Array(items, ..) => items.iter().all(flattens_plainly),
        _ => false,
    }
}

/// What `list`, a stage nothing has read yet, pulls.
// Cost: O(1).
fn untouched_source(list: &crate::value::LazyList) -> Option<Value> {
    let pulled = list
        .cache
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .as_ref()
        .is_some_and(|elements| !elements.is_empty());
    if pulled {
        return None;
    }
    let spec = list.lazy_pipe.as_ref()?;
    let spec = spec
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    (spec.source_idx == 0 && !spec.done).then(|| spec.source.clone())
}

/// The `.map` / `.grep` Seq nothing has read that `list`, a stage nothing has
/// read either, pulls: directly or through the pipe `map_grep_stream` builds.
// Cost: O(1).
fn unread_source(list: &crate::value::LazyList) -> Option<Value> {
    let source = untouched_source(list)?;
    if source.is_seq_value() {
        let ValueView::Seq(body) = source.view() else {
            return None;
        };
        let unread = body.is_cached_map_grep_source() && body.is_empty();
        return unread.then(|| source.clone());
    }
    let ValueView::LazyList(pipe) = source.view() else {
        return None;
    };
    let streams = pipe.lazy_pipe.as_ref().is_some_and(|spec| {
        matches!(
            spec.lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .index_transform,
            Some(crate::value::IndexTransform::Identity)
        )
    });
    if streams { unread_source(&pipe) } else { None }
}

/// A question about one callback of a `.map` / `.grep`.
type CallbackTest<'a> = dyn Fn(&Value) -> bool + 'a;

impl Interpreter {
    /// Every element of the unread stage `list`, by the built-in call it
    /// stands for ([`note_stage`]): the callback runs in one bulk loop,
    /// then the call reads its results. `None` when the stage has to be
    /// stepped.
    // Cost: the callback's calls plus the built-in call's.
    pub(super) fn whole_stage_call(
        &mut self,
        list: &crate::value::LazyList,
    ) -> Option<Result<Vec<Value>, RuntimeError>> {
        let (method, args) = {
            let spec = list.lazy_pipe.as_ref()?;
            let spec = spec
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            spec.whole_call.clone()?
        };
        if method == crate::sym!("grep") {
            return self.whole_numbered_grep(list, args);
        }
        let source = unread_source(list)?;
        if method == crate::sym!("flat") {
            // The stage flattens what may run code; the source has run in
            // bulk either way.
            let ValueView::Seq(body) = source.view() else {
                return None;
            };
            let elements = match self.reify_seq_body(&body) {
                Ok(elements) => elements,
                Err(e) => return Some(Err(e)),
            };
            if !elements.iter().all(flattens_plainly) {
                return None;
            }
        }
        Some(
            self.try_compiled_method_or_interpret_sym(source, method, args)
                .and_then(|result| match result.view() {
                    ValueView::Seq(body) => self.reify_seq_body(&body),
                    _ => Ok(result.as_list_items().unwrap_or_default().to_vec()),
                }),
        )
    }

    /// Every element of the unread stage `list`, a `.grep` with the adverbs
    /// `form` ([`note_numbered_grep`]), matched in one loop.
    // Cost: O(n) matcher calls, n = elements of the source.
    fn whole_numbered_grep(
        &mut self,
        list: &crate::value::LazyList,
        form: Vec<Value>,
    ) -> Option<Result<Vec<Value>, RuntimeError>> {
        let source = match untouched_source(list)? {
            listed if matches!(listed.view(), ValueView::Array(..)) || listed.is_range() => listed,
            _ => {
                let unread = unread_source(list)?;
                match unread.view() {
                    ValueView::Seq(body) => body.listed_array(),
                    _ => None,
                }
                .unwrap_or(unread)
            }
        };
        let mut args = vec![
            list.lazy_pipe
                .as_ref()?
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .func
                .clone(),
        ];
        args.extend(form);
        Some(
            self.grep_now(source, &args)
                .and_then(|result| match result.view() {
                    ValueView::Seq(body) => self.reify_seq_body(&body),
                    _ => Ok(result.as_list_items().unwrap_or_default().to_vec()),
                }),
        )
    }

    /// Whether nothing can tell when the callbacks of this unread `.map` /
    /// `.grep` run (see the module comment).
    // Cost: O(b + n), b = bytecode of the callbacks, n = the implied names.
    pub(super) fn map_grep_is_silent(&self, body: &SeqBody) -> bool {
        self.callbacks_are_silent(&|silent| body.map_grep_callbacks_all(silent))
    }

    /// Whether nothing can tell the callback `downstream` and those of `chain`
    /// it reads from taking turns per element from each of them running over
    /// the whole list: none has an effect, so none sees one either. (A Regex
    /// has one on the others: it sets the `$/` they may read.)
    // Cost: O(b + n + e), b = bytecode of the callbacks, n = the implied
    // names, e = elements of the list below the chain.
    pub(super) fn chain_is_silent(
        &self,
        chain: &crate::value::MapGrepChain,
        downstream: Option<&Value>,
    ) -> bool {
        downstream.is_some_and(|downstream| {
            self.callbacks_are_silent(&|silent| {
                let silent = |callback: &Value| {
                    !matches!(callback.view(), ValueView::Regex(_)) && silent(callback)
                };
                silent(downstream) && chain.upstream_callbacks_all(&silent)
            })
        })
    }

    /// [`Self::map_grep_is_silent`] for the matcher of a `.grep`.
    // Cost: O(b + n), b = bytecode of `matcher`, n = the implied names.
    pub(crate) fn matcher_is_silent(&self, matcher: &Value) -> bool {
        self.callbacks_are_silent(&|silent| silent(matcher))
    }

    /// Whether `all` finds nothing to see in any of the callbacks it asks
    /// about.
    // Cost: O(b + n), b = bytecode of the callbacks, n = the implied names.
    fn callbacks_are_silent(&self, all: &dyn Fn(&CallbackTest) -> bool) -> bool {
        if !self.dispatch.user_declared_infix_ops.is_empty() {
            return false;
        }
        let registry = self.types.registry();
        let user = &registry.user_method_names;
        if !user.is_empty()
            && IMPLIED_METHODS
                .iter()
                .any(|name| user.contains(&Symbol::intern(name)))
        {
            return false;
        }
        all(&|callback| match callback.view() {
            ValueView::Sub(data) => data.compiled_code.as_ref().is_some_and(|code| {
                code.closure_compiled_codes.is_empty()
                    && data.param_defs.iter().all(|param| {
                        param.where_constraint.is_none()
                            && param.default.is_none()
                            && param.type_constraint.is_none()
                    })
                    && code.ops.iter().all(|op| {
                        silent_op(op)
                            || called_method(code, op).is_some_and(|name| {
                                !user.contains(&name) && SILENT_METHODS.contains(&name.as_str())
                            })
                    })
            }),
            ValueView::Int(_) | ValueView::Str(_) | ValueView::Num(_) => true,
            ValueView::Package(name) => Self::is_builtin_type(name.as_str()),
            // A regex without interpolation, a code block or a named rule.
            ValueView::Regex(pattern) => {
                !pattern.contains(['{', '$', '@', '&', ':', '%'])
                    && !pattern.replace("<[", "").replace("<-[", "").contains('<')
            }
            _ => false,
        })
    }
}
