//! The method calls a light closure body may make
//! (`light_closure_shape`, ADR-23784 step 5).
//!
//! A call whose receiver is one of the closure's own variables, or the value
//! of an expression, needs nothing the light call does not have, as long as
//! the frame has an env tier of its own: the call path looks the receiver up
//! by name, and a callee binds an `is rw` parameter to the variable an
//! argument names.

use crate::opcode::arg_descriptor::arg_source_variable;
use crate::opcode::{CompiledCode, OpCode};
use crate::symbol::Symbol;

/// What the light call must supply for one method call.
pub(crate) enum LightMethodSite {
    /// A 0-argument call right after the read of parameter `slot`. It needs no
    /// env tier when the site's memoized pure row answers it.
    Param { slot: u32 },
    /// Any other call. `captured`: the enclosing variable that is the
    /// receiver.
    Framed { captured: Option<Symbol> },
}

/// How the light call runs the method call at `ip`, `None` when it cannot.
// Cost: O(|name|).
pub(crate) fn light_method_site(
    cc: &CompiledCode,
    ip: usize,
    topic_param: bool,
) -> Option<LightMethodSite> {
    let (name_idx, receiver) = match cc.ops[ip] {
        OpCode::CallMethodMut {
            name_idx,
            target_name_idx,
            target_slot,
            modifier_idx: None,
            quoted: false,
            ..
        } => (name_idx, Some((target_name_idx, target_slot))),
        OpCode::CallMethod {
            name_idx,
            modifier_idx: None,
            quoted: false,
            ..
        } => (name_idx, None),
        _ => return None,
    };
    // `leave $code:` compares its target with the frame it finds by name.
    if !cc
        .const_sym(name_idx)
        .with_str(|name| plain_method_name(name) && name != "leave")
    {
        return None;
    }
    let Some((target_name_idx, target_slot)) = receiver else {
        return Some(LightMethodSite::Framed { captured: None });
    };
    let target = cc.const_sym(target_name_idx);
    let slot = match target_slot {
        Some(slot) if (slot as usize) < cc.locals.len() => slot,
        Some(_) => return None,
        None if topic_param && target == crate::symbol::wk::topic() => cc.locals.len() as u32 - 1,
        None if target == crate::sym!("self") => {
            return Some(LightMethodSite::Framed { captured: None });
        }
        None if names_type_term(cc, target) => {
            return Some(LightMethodSite::Framed { captured: None });
        }
        None => {
            return target
                .with_str(captured_receiver_name)
                .then_some(LightMethodSite::Framed {
                    captured: Some(target),
                });
        }
    };
    let bare_call = matches!(
        cc.ops[ip],
        OpCode::CallMethodMut {
            arity: 0,
            arg_sources_idx: None,
            named_spec_idx: None,
            ..
        }
    );
    let just_read = ip > 0 && matches!(cc.ops[ip - 1], OpCode::GetLocal(s) if s == slot);
    Some(if bare_call && just_read {
        LightMethodSite::Param { slot }
    } else {
        LightMethodSite::Framed { captured: None }
    })
}

/// Whether the receiver called `target` is the type object a bare word names
/// (`{ Node.new(...) }`), and no variable around the closure: nothing is
/// written back to it. The light call runs only while each bare word of the
/// body answers a type object (`LightClosureShape::bare_words`).
// Cost: O(n), n = ops.
fn names_type_term(cc: &CompiledCode, target: Symbol) -> bool {
    !cc.upvalue_syms.contains(&target)
        && cc.ops.iter().any(
            |op| matches!(op, OpCode::GetBareWord(name_idx, _) if cc.const_sym(*name_idx) == target),
        )
}

/// Whether the name constant `name_idx` is an `@` or `%` variable around the
/// closure, whose name is an ordinary one.
// Cost: O(|name| + l), l = locals.
pub(crate) fn captured_aggregate(cc: &CompiledCode, name_idx: u32) -> bool {
    let sym = cc.const_sym(name_idx);
    sym.with_str(|name| name.starts_with(['@', '%']) && captured_receiver_name(name))
        && !cc.locals_sym.contains(&sym)
}

/// Whether `cc`, a topic-in-a-slot twin, reads its topic after a method call,
/// which may have written the variable the topic is.
// Cost: O(n), n = ops.
pub(crate) fn topic_read_after_method(cc: &CompiledCode) -> bool {
    let topic = cc.locals.len() as u32 - 1;
    let called = cc
        .ops
        .iter()
        .position(|op| matches!(op, OpCode::CallMethodMut { .. } | OpCode::CallMethod { .. }));
    called.is_some_and(|at| {
        cc.ops[at..].iter().any(
            |op| matches!(op, OpCode::GetLocal(s) | OpCode::GetLocalDeferred(s) if *s == topic),
        )
    })
}

/// The built-in functions that act on their arguments alone: none reads or
/// writes a variable of the frame that calls it, or leaves that frame.
// Cost: O(|name|).
pub(crate) fn frame_free_builtin(name: &str) -> bool {
    matches!(
        name,
        "abs"
            | "floor"
            | "ceiling"
            | "round"
            | "truncate"
            | "sign"
            | "sqrt"
            | "exp"
            | "log"
            | "log2"
            | "log10"
            | "sin"
            | "cos"
            | "tan"
            | "asin"
            | "acos"
            | "atan"
            | "atan2"
            | "sinh"
            | "cosh"
            | "tanh"
            | "min"
            | "max"
            | "sum"
            | "chars"
            | "uc"
            | "lc"
            | "tc"
            | "fc"
            | "flip"
            | "trim"
            | "trim-leading"
            | "trim-trailing"
            | "substr"
            | "index"
            | "rindex"
            | "ord"
            | "chr"
            | "join"
            | "sprintf"
            | "elems"
            | "reverse"
            | "defined"
            | "keys"
            | "values"
    )
}

/// The enclosing variables the arguments of the call at `ip` are, which the
/// callee may bind.
// Cost: O(a), a = the call's arguments.
pub(crate) fn captured_arg_sources(cc: &CompiledCode, ip: usize) -> Vec<Symbol> {
    let mut names = arg_source_names(cc, ip);
    names.retain(|sym| !cc.locals_sym.contains(sym));
    names
}

/// Whether an argument of the call at `ip` is a variable of the body's own.
// Cost: O(a), a = the call's arguments.
pub(crate) fn names_own_argument(cc: &CompiledCode, ip: usize) -> bool {
    arg_source_names(cc, ip)
        .iter()
        .any(|sym| cc.locals_sym.contains(sym))
}

/// The variables the arguments of the call at `ip` are.
// Cost: O(a), a = the call's arguments.
fn arg_source_names(cc: &CompiledCode, ip: usize) -> Vec<Symbol> {
    let (OpCode::CallMethodMut {
        arg_sources_idx: Some(idx),
        ..
    }
    | OpCode::CallMethod {
        arg_sources_idx: Some(idx),
        ..
    }
    | OpCode::CallOnValue {
        arg_sources_idx: Some(idx),
        ..
    }
    | OpCode::CallOnCodeVar {
        arg_sources_idx: Some(idx),
        ..
    }) = cc.ops[ip]
    else {
        return Vec::new();
    };
    let Some(items) = cc.constants[idx as usize].as_array_data() else {
        return Vec::new();
    };
    items
        .iter()
        .filter_map(arg_source_variable)
        .map(|name| Symbol::intern(&name))
        .collect()
}

/// A method that acts on nothing of the frame calling it: a plain name, and
/// not one of the built-ins that read the caller's variables or leave its
/// frame.
// Cost: O(|name|).
fn plain_method_name(name: &str) -> bool {
    name.starts_with(|c: char| c.is_alphabetic() || c == '_')
        && !name.contains(':')
        && !matches!(
            name,
            "VAR"
                | "WHAT"
                | "EVAL"
                | "EVALFILE"
                | "CALL-ME"
                | "return"
                | "return-rw"
                | "fail"
                | "throw"
                | "rethrow"
                | "resume"
                | "take"
                | "take-rw"
                | "emit"
                | "done"
                | "callsame"
                | "nextsame"
                | "callwith"
                | "nextwith"
                | "samewith"
        )
}

/// The storage name of an ordinary `$`, `@` or `%` variable: no twigil,
/// package or internal mark, and neither the topic nor `self`.
// Cost: O(|name|).
fn captured_receiver_name(name: &str) -> bool {
    let bare = name.strip_prefix(['@', '%']).unwrap_or(name);
    bare.starts_with(|c: char| c.is_alphabetic())
        && bare
            .chars()
            .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''))
        && name != "self"
}
