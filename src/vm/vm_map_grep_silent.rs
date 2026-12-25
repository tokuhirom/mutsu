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
use crate::opcode::CompiledCode;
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
            | OpCode::Decont
            | OpCode::Add
            | OpCode::Sub
            | OpCode::Mul
            | OpCode::Div
            | OpCode::Mod
            | OpCode::Pow
            | OpCode::IntDiv
            | OpCode::IntMod
            | OpCode::Negate
            | OpCode::Not
            | OpCode::BoolCoerce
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
    )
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

/// Record on the new stage `list` that it is `method(args)` of an unread
/// `.map` / `.grep`, when its elements cannot run user code of their own
/// (a `:as` or `:with` callback takes turns with the source's).
// Cost: O(a), a = arguments.
pub(crate) fn note_whole_call(list: &crate::value::LazyList, method: &str, args: &[Value]) {
    let plain = |value: &Value| matches!(value.view(), ValueView::Int(_) | ValueView::Bool(_));
    let plain_args = args.iter().all(|arg| match arg.view() {
        ValueView::Pair(_, value) => plain(value),
        _ => plain(arg),
    });
    if !plain_args || unread_source(list).is_none() {
        return;
    }
    if let Some(spec) = &list.lazy_pipe {
        spec.lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .whole_call = Some((Symbol::intern(method), args.to_vec()));
    }
}

/// Whether `value` is a Seq, a lazy list or an object, which may iterate by a
/// method of its own, or a list with one inside.
// Cost: O(n), n = nested elements.
fn holds_unread(value: &Value) -> bool {
    let value = value.deref_container();
    matches!(
        value.view(),
        ValueView::LazyList(_) | ValueView::Instance { .. }
    )
        || value.is_seq_value()
        || value
            .as_list_items()
            .is_some_and(|items| items.iter().any(holds_unread))
}

/// The `.map` / `.grep` Seq nothing has read that `list`, a stage nothing has
/// read either, pulls: directly or through the pipe `map_grep_stream` builds.
// Cost: O(1).
fn unread_source(list: &crate::value::LazyList) -> Option<Value> {
    let pulled = list
        .cache
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .as_ref()
        .is_some_and(|elements| !elements.is_empty());
    if pulled {
        return None;
    }
    let source = {
        let spec = list.lazy_pipe.as_ref()?;
        let spec = spec
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if spec.source_idx != 0 || spec.done {
            return None;
        }
        spec.source.clone()
    };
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

impl Interpreter {
    /// Every element of the unread stage `list`, by the built-in call it
    /// stands for ([`note_whole_call`]): the callback runs in one bulk loop,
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
        let source = unread_source(list)?;
        if method == crate::sym!("flat") {
            // A callback that answers a Seq of its own leaves it to the stage,
            // which pulls it; the source has run in bulk either way.
            let ValueView::Seq(body) = source.view() else {
                return None;
            };
            let elements = match self.reify_seq_body(&body) {
                Ok(elements) => elements,
                Err(e) => return Some(Err(e)),
            };
            if elements.iter().any(holds_unread) {
                return None;
            }
        }
        Some(
            self.call_method_with_values(source, method.as_str(), args)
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
        body.map_grep_callbacks_all(&|callback| match callback.view() {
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
