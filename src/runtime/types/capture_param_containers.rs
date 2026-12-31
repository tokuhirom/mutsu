//! A `|c` capture parameter keeps the caller's containers (#11295).
//!
//! Raku binds every argument of a Capture raw: `sub f(|c) { g(|c) }` hands `g`
//! the very containers `f` was called with, so an `is rw` / `\x` parameter of
//! `g` writes the caller's variable (`sub g($x is rw) { $x++ }; f($a)` bumps
//! `$a`). mutsu's `|c` binder used to strip every argument down to its value,
//! so the forwarded slip carried nothing writable and `g` died with "expects a
//! writable container".
//!
//! The capture now stores, for each positional argument that names a plain
//! scalar caller variable, a shared `ContainerRef` cell (the caller's live
//! cell when it already holds one, else a fresh one), and records a
//! per-element writeback in `rw_bindings` — the `*@v is raw` slurpy's
//! encoding — so the cell's final value reaches the caller's variable at
//! return, exactly as for a directly bound `is rw` parameter. A fresh cell is
//! also installed in the callee env under the caller's name, unless that name
//! is one of the callee's own parameters (`sub f($y, |c)` called as
//! `f(1, $y)`). A later forward (`g(|c)`) slips the cells, which the binder
//! already accepts as writable lvalues. The call capture `nqp::usecapture`
//! records reuses this routine (`runtime::call_capture`).

use super::*;
use crate::runtime::types::signature::{
    encode_capture_named_rw_param, encode_slurpy_rw_param, indexed_varref_from_value,
};

/// Where a capture argument was read from: the caller's variable name (the
/// `WrapVarRef` tag's, else the call's `arg_sources` entry) and that
/// variable's slot in the caller, when known
/// ([`Interpreter::arg_source_slot`]).
#[derive(Clone, Copy)]
pub(in crate::runtime) struct CaptureSource<'a> {
    pub(in crate::runtime) name: Option<&'a String>,
    pub(in crate::runtime) slot: Option<u32>,
}

/// Which lane of a `|c` capture an argument lands in.
enum CapturePosition {
    /// The `n`th positional element.
    Positional(usize),
    /// A named argument whose call-site source is a variable by construction
    /// (`:key($var)`): an undefined `$var` reads as a type object, but it is
    /// not a bare type name.
    Named,
}

pub(crate) use crate::opcode::BARE_NAMED_SOURCE;

impl Interpreter {
    /// The value a `|c` capture stores for positional argument `raw_arg`
    /// (already known not to be a named Pair). `source` is the caller's
    /// variable name the argument was read from — the `WrapVarRef` tag's name,
    /// else the call's `arg_sources` entry. When it names a writable plain
    /// scalar, the argument becomes a shared cell (installed under that name
    /// unless it is one of `callee_params`) and a writeback for element
    /// `elem_idx` of the capture bound as `capture_key` is pushed onto
    /// `rw_bindings`; any other argument is stored as its value.
    // Cost: O(1) (one env probe + one cell allocation).
    pub(in crate::runtime) fn capture_positional_container(
        &mut self,
        raw_arg: &Value,
        source: CaptureSource<'_>,
        capture_key: Option<&str>,
        elem_idx: usize,
        rw_bindings: &mut Vec<(String, String)>,
        callee_params: &[ParamDef],
    ) -> Value {
        self.capture_container_impl(
            raw_arg,
            source,
            capture_key,
            CapturePosition::Positional(elem_idx),
            rw_bindings,
            callee_params,
        )
    }

    /// [`Self::capture_positional_container`] for either lane. For a
    /// [`CapturePosition::Named`] argument the call site already said
    /// `arg_source` is a variable (`:key($var)`), so an undefined `$var` --
    /// which reads as a type object -- is not mistaken for a bare type name.
    fn capture_container_impl(
        &mut self,
        raw_arg: &Value,
        origin: CaptureSource<'_>,
        capture_key: Option<&str>,
        position: CapturePosition,
        rw_bindings: &mut Vec<(String, String)>,
        callee_params: &[ParamDef],
    ) -> Value {
        let (elem_idx, source_is_variable) = match position {
            CapturePosition::Positional(idx) => (idx, false),
            CapturePosition::Named => (0, true),
        };
        let value = unwrap_varref_value(raw_arg.clone());
        // A cell the caller already handed over (a forwarded capture's element,
        // a `deepmap` leaf) is kept as is: it already is the caller's container.
        if value.is_container_ref() {
            return value;
        }
        let Some(capture_key) = capture_key else {
            return value;
        };
        let varref = indexed_varref_from_value(raw_arg);
        // An element-indexed source (`f(@a[0])`) is an array slot, not an env
        // entry a cell can replace; it keeps the plain value.
        if matches!(varref, Some((_, _, Some(_)))) {
            return value;
        }
        let Some(source) = varref
            .map(|(name, _, _)| name)
            .or_else(|| origin.name.cloned())
        else {
            return value;
        };
        // Only a plain `$` scalar variable (`$a` is recorded as `a`): `@`/`%`
        // sources are reference types whose mutations are already shared, and
        // `self` and the other twigils are not caller lexicals a cell may
        // replace.
        // A sigilless source is named by its term key (`\c`, ADR-12441).
        // A dynamic one (`*d`) is found by its name, like any by-name variable.
        let dynamic = source.strip_prefix('*');
        if dynamic.is_some() && self.env.get(&source).is_none() {
            return value;
        }
        let plain_scalar = source != "self"
            && dynamic
                .or_else(|| crate::runtime::term_names::term_spelling(&source))
                .unwrap_or(&source)
                .as_bytes()
                .first()
                .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_');
        if !plain_scalar {
            return value;
        }
        // Every `my $` shares one name, so the name says nothing about which
        // variable this is (`f(my $ = 1, my $ = 2)`), and nothing reads the
        // variable after the call: the capture holds a container of its own.
        if source == crate::ast::ANON_SCALAR_PARAM {
            return value.into_container_ref();
        }
        // A type object read through a name that is not a local (`f(Int)`,
        // `f(C1)`) is a value, not a variable; nor is a readonly / sigilless
        // value binding (`my \t = Person`) or a Proxy the caller holds.
        // A name the calling frame declares as a local is a variable, whatever
        // it holds (an undefined one reads as a type object); a bare type name
        // is not a local.
        let source_is_variable = source_is_variable || self.caller_declares_local(&source);
        if !source_is_variable
            && matches!(value.view(), ValueView::Package(_))
            && origin.slot.is_none()
        {
            return value;
        }
        if self.name_is_readonly_binding(&source) {
            return value;
        }
        // The caller's own slot may hold the cell while its env does not
        // (a light-path frame keeps an `is rw` parameter's shared cell in
        // its slot only, and the callee's env no longer sees the caller's
        // names): that cell is the caller's container (#13921).
        if dynamic.is_none()
            && let Some(cell) = self.caller_slot_cell(&source, origin.slot)
        {
            return Self::bound_container(cell);
        }
        // A caller local the call-frame record names is promoted to a cell in
        // place, and the capture element is that cell: nothing is installed
        // under the caller's name or written back at exit (ADR-19693 D1,
        // stage 4). A sigilless term owns no Scalar, so it is never promoted.
        if dynamic.is_none()
            && let Some(cell) = self.caller_slot_rw_cell(&source, raw_arg, origin.slot)
        {
            return cell;
        }
        // A by-name caller lexical (`wrap :deps(my $d), { ... $d ... }`, a
        // mainline declaration made inside an argument) that an escaping
        // closure shares lives as a cell in the CALLER's env, which a callee
        // frame of its own (a pointy block) does not see: use that cell, or the
        // block would read a snapshot while the call runs (#16121).
        if self.env.get(&source).is_none()
            && let Some(cell) = self
                .last_caller_env()
                .and_then(|env| env.get(&source).cloned())
                .filter(|cell| matches!(cell.view(), ValueView::ContainerRef(_)))
        {
            crate::value::name_container_cell(&cell, &source);
            rw_bindings.push((encode_slurpy_rw_param(capture_key, elem_idx, None), source));
            return cell;
        }
        let cell = match self.env.get(&source).cloned() {
            Some(existing) if matches!(existing.view(), ValueView::ContainerRef(_)) => existing,
            Some(existing) if matches!(existing.view(), ValueView::Proxy { .. }) => return value,
            // A sigilless term owns no container: it is the value it was bound
            // to (`my \t = 4; f(k => t)`), or the cell found above.
            _ if crate::runtime::term_names::term_spelling(&source).is_some() => return value,
            _ => {
                let fresh = crate::gc::Gc::new(crate::value::ContainerCell::new(value));
                // The caller's baked slot writes no type record for a later
                // by-name check to find: the cell carries it (ADR-21148).
                if let Some(constraint) = self.caller_baked_scalar_type(&source) {
                    crate::value::register_container_constraint_named(
                        &fresh,
                        &constraint,
                        &format!("${source}"),
                    );
                }
                let cell = Value::container_ref(fresh);
                // Installed under the caller's name, so a write the body makes
                // to that name (an `is rw` callee's writeback, a `callsame`
                // through a wrapper) and a write through the capture land in
                // the same cell. Not when the name is one of the callee's own
                // parameters (`sub f($y, |c)` called as `f(1, $y)`): the
                // parameter stays the callee's, and the cell is written back
                // at return.
                if !callee_params.iter().any(|pd| pd.name == source) {
                    self.env.insert(source.clone(), cell.clone());
                }
                cell
            }
        };
        crate::value::name_container_cell(&cell, &source);
        rw_bindings.push((encode_slurpy_rw_param(capture_key, elem_idx, None), source));
        cell
    }

    /// The value a `|c` capture stores for the named argument `key` => `val`.
    /// `arg_source` is the call's source descriptor for it (`key=var` for
    /// `:key($var)`); a plain scalar caller variable becomes the same shared
    /// cell a positional one does, with its writeback keyed by the name, so
    /// `sub f(|c) { g(|c) }; f(:p($a))` lets an `is raw` / `is rw` named
    /// parameter of `g` write `$a` (#16121, Deps' `deps-root :deps(my $root)`).
    // Cost: O(1).
    pub(in crate::runtime) fn capture_named_container(
        &mut self,
        key: &str,
        val: &Value,
        arg_source: Option<&String>,
        capture_key: Option<&str>,
        rw_bindings: &mut Vec<(String, String)>,
        callee_params: &[ParamDef],
    ) -> Value {
        let (Some(capture_key), Some(var)) = (
            capture_key,
            arg_source
                .and_then(|source| source.split_once('='))
                .filter(|(k, _)| *k == key)
                .map(|(_, var)| var.to_string()),
        ) else {
            return val.clone();
        };
        let mut recorded = Vec::new();
        let cell = self.capture_container_impl(
            val,
            CaptureSource {
                name: Some(&var),
                slot: val.varref_slot().filter(|slot| *slot != u32::MAX),
            },
            Some(capture_key),
            CapturePosition::Named,
            &mut recorded,
            callee_params,
        );
        for (_, source) in recorded {
            rw_bindings.push((encode_capture_named_rw_param(capture_key, key), source));
        }
        cell
    }

    /// Whether the variable of a named argument's source descriptor
    /// (`key=var`) holds no container: the topic of a loop over values, a
    /// sigilless term, `my $v := 5`.
    // Cost: O(k), k = descriptor length.
    pub(crate) fn named_source_is_readonly(&self, source: &str) -> bool {
        source == BARE_NAMED_SOURCE
            || source
                .split_once('=')
                .is_some_and(|(_, var)| self.name_is_readonly_binding(var))
    }

    /// Whether a named argument's source descriptor (`key=var`) names a `$`
    /// variable that may be assigned. A sigilless term owns no container.
    // Cost: O(k), k = descriptor length.
    pub(crate) fn names_writable_variable(&self, source: &str) -> bool {
        source.split_once('=').is_some_and(|(_, var)| {
            !var.starts_with(['@', '%', '&'])
                && crate::runtime::term_names::term_spelling(var).is_none()
                && !self.name_is_readonly_binding(var)
        })
    }

    /// Whether the frame that issued the call being bound declares a local
    /// named `source`.
    // Cost: O(l), l = the caller's locals.
    fn caller_declares_local(&self, source: &str) -> bool {
        let Some(frame) = self.call_frames.last() else {
            return false;
        };
        if frame.caller_code == 0 {
            return false;
        }
        // SAFETY: `caller_code` is the address of the `CompiledCode` the
        // caller was running when it pushed this frame; that caller is
        // suspended until the frame pops, so its code is alive while the
        // frame is on `call_frames` (as in `caller_slot_cell`).
        let caller = unsafe { &*(frame.caller_code as *const crate::opcode::CompiledCode) };
        caller.locals.iter().any(|name| name == source)
    }

    /// The shared cell the calling frame's slot of its local `source` holds:
    /// the frame that issued the call being bound is the innermost suspended
    /// one. `slot` is the slot the call site's `WrapVarRef` resolved; a
    /// method call's arguments carry none, and then the caller's only local
    /// of that name is the one (a name it declares twice is left alone). A
    /// slot-closed `for` topic is stored under its private slot name while
    /// its argument source is spelled `_` (#19738).
    // Cost: O(1) with `slot`; O(l) without, l = the caller's locals.
    pub(crate) fn caller_slot_cell(&self, source: &str, slot: Option<u32>) -> Option<Value> {
        let frame = self.call_frames.last()?;
        if frame.caller_code == 0 {
            return None;
        }
        // SAFETY: `caller_code` is the address of the `CompiledCode` the
        // caller was running when it pushed this frame; that caller is
        // suspended until the frame pops, so its code is alive while the
        // frame is on `call_frames`.
        let caller = unsafe { &*(frame.caller_code as *const crate::opcode::CompiledCode) };
        let slot = match slot.filter(|slot| *slot != u32::MAX) {
            Some(slot) => {
                let slot = slot as usize;
                caller.locals.get(slot).filter(|name| {
                    *name == source
                        || (source == "_"
                            && caller.locals_sym.get(slot).is_some_and(|sym| {
                                crate::symbol::wk::is_topic_slot_sym(*sym)
                            }))
                })?;
                slot
            }
            None => {
                let mut named = caller
                    .locals
                    .iter()
                    .enumerate()
                    .filter(|(_, name)| *name == source)
                    .map(|(i, _)| i);
                let first = named.next()?;
                if named.next().is_some() {
                    return None;
                }
                first
            }
        };
        let base = frame.saved_locals_base.as_ref()?.base();
        let region = self.locals.all_slots().get(base..self.locals.base())?;
        region.get(slot).filter(|v| v.is_container_ref()).cloned()
    }
}

impl crate::runtime::dispatch_state::DispatchState {
    /// `{*}` and `callsame` redispatch with the containers the call bound
    /// (ADR-19693 D1, "a redispatch keeps the containers"). The redispatch
    /// frame whose dispatch token is `token` (a proto body's, a method
    /// wrapper chain's) recorded the call's arguments before its routine
    /// bound them; `cells` are the caller containers that routine's `|`
    /// capture took for argument `i` of `call_args`, the bind's own
    /// arguments. Each becomes the frame's argument, so the candidate binds
    /// the container rather than resolving the caller's variable by name. A
    /// wrapper is called with the invocant first, so its arguments are the
    /// frame's shifted by one; any other shape, or an argument that is not
    /// the frame's, is left alone.
    // Cost: O(s + c), s = the proto and method dispatch stacks' depth, c = `cells`.
    pub(in crate::runtime) fn hand_capture_containers(
        &mut self,
        token: u64,
        call_args: &[Value],
        cells: Vec<(usize, Value)>,
    ) {
        let frame_args = if let Some(frame) = self
            .proto_dispatch_stack
            .iter_mut()
            .rev()
            .find(|frame| frame.dispatch_token == token)
        {
            &mut frame.args
        } else if let Some(frame) = self
            .method_dispatch_stack
            .iter_mut()
            .rev()
            .find(|frame| frame.dispatch_token == token)
        {
            &mut frame.args
        } else {
            return;
        };
        let offset = if frame_args.len() == call_args.len() {
            0
        } else if frame_args.len() + 1 == call_args.len() {
            1
        } else {
            return;
        };
        // The call may have put the container of a captured variable into its
        // argument since (`seat_captured_arguments`).
        let is_argument = |raw: &Value, arg: &Value| {
            raw.same_binding(arg)
                || raw.varref_slot() == Some(u32::MAX)
                    && raw
                        .unwrap_varref()
                        .deref_container()
                        .same_binding(&arg.unwrap_varref().deref_container())
        };
        for (i, cell) in cells {
            let Some(j) = i.checked_sub(offset) else {
                continue;
            };
            if let Some(arg) = frame_args.get_mut(j)
                && call_args.get(i).is_some_and(|raw| is_argument(raw, arg))
            {
                *arg = cell;
            }
        }
    }
}
