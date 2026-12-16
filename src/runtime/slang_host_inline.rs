//! The slang host on the program interpreter (ADR-17558 §2.8, slice 4b).
//!
//! A slang module the program interpreter loaded at parse time (slice 4a) has
//! its productions run by that same interpreter: the parser's request reaches
//! it through the compile-time loader as a nested call on the parse's own
//! thread. The protocol:
//!
//! ```text
//! parser  -> run_in_process_slang_hook(rule, source)   the slang's token
//!            -> in_process_back_call(rule, pos)          a core rule (`<block>`)
//!               -> the parser's back-call answer
//!            <- (end, node)
//! parser  <- (end, node)
//! ```
//!
//! The unit's parser state is suspended while the hook's own code runs (it may
//! parse: a regex compiled at run time, an `EVAL`) and put back for each
//! back-call, which parses the unit's text in the unit's state. A production
//! runs in the interpreter that runs the unit, so what it builds (a class, a
//! registration an action makes) is already there, at parse time, as on
//! rakudo. (The separate activation interpreter and the replays of what its
//! productions did, ADR-13370 and ADR-17243, are retired: ADR-17558 §7.20.)

use super::*;
use crate::compile_time_loader::CompileTimeLoader;
use crate::slang_link::{BackCall, BackCallDynamics, HookRequest, HostAnswer};
use std::cell::RefCell;

/// One in-process hook that is running.
struct InlineHook {
    /// The parser's answer to a back-call, borrowed for the hook's extent.
    back_call: *mut BackCall<'static>,
    /// The unit's parser state, suspended while the hook's own code runs
    /// (`None` while a back-call has it in place).
    unit_parse: Option<crate::parser::unit_state::SuspendedUnit>,
    /// The source file of the unit whose production the hook runs, when it
    /// started: code its action compiles from the unit's code belongs to that
    /// unit (ADR-19959 §7.2).
    unit_file: Option<Symbol>,
    /// The variables the enclosing scopes of the production declare, by
    /// sigiled name, with their declaring statement's start offset
    /// (`parser::visible_scope_vars`).
    outer_vars: std::collections::HashMap<String, u32>,
    /// The `infix:<…>` routines the unit's open scopes declare, as of the
    /// last time its parser state was in place (the hook's start or its
    /// latest back-call): a block's `sub infix:«>»` the code a production
    /// builds applies (`parser::visible_user_infix_subs`, #20165).
    unit_operators: Vec<String>,
}

thread_local! {
    /// The in-process hooks running on this thread, innermost last (a slang
    /// production in a block another one's back-call parsed).
    static INLINE_HOOKS: RefCell<Vec<InlineHook>> = const { RefCell::new(Vec::new()) };
}

/// Whether an in-process slang hook is running on this thread.
// Cost: O(1).
pub(crate) fn in_process_hook_running() -> bool {
    INLINE_HOOKS.with(|hooks| !hooks.borrow().is_empty())
}

impl Interpreter {
    /// Run the production `request` of a slang this interpreter hosts, with
    /// `back_call` answering the core productions its token reaches back for.
    // Cost: the slang's token and action, plus one back-call per core rule.
    pub(crate) fn run_in_process_slang_hook(
        &mut self,
        request: HookRequest,
        back_call: &mut BackCall<'_>,
    ) -> HostAnswer {
        let back_call: *mut BackCall<'_> = back_call;
        // SAFETY: only the lifetime is erased. The entry holding the pointer
        // is popped before this function returns, while `back_call`'s borrow
        // is still live, and `in_process_back_call` dereferences it only while
        // the entry is on the stack.
        let back_call: *mut BackCall<'static> = unsafe { std::mem::transmute(back_call) };
        // Read from the unit's parser state before it is suspended.
        let outer_vars = crate::parser::visible_scope_vars();
        let unit_operators = crate::parser::visible_user_infix_subs();
        let unit_parse = crate::parser::unit_state::suspend();
        INLINE_HOOKS.with(|hooks| {
            hooks.borrow_mut().push(InlineHook {
                back_call,
                unit_parse: Some(unit_parse),
                unit_file: self.current_source_file_sym(),
                outer_vars,
                unit_operators,
            })
        });
        let answer = self.hook_answer(request);
        // Dropping the entry puts the unit's parser state back.
        let hook = INLINE_HOOKS.with(|hooks| hooks.borrow_mut().pop());
        drop(hook);
        answer
    }

    /// Run `body`, which builds a code object from the unit's code for a slang
    /// action (a `RakuAST` node's `.meta-object`), as code of the unit whose
    /// production the innermost in-process hook runs (ADR-19959 §7.2): a
    /// closure the tree builds belongs to that unit, whichever module's code
    /// (`Mold::Compiler.compile-block-expr`) asked for it, so the operators
    /// and imports in scope for it are the unit's. Outside an in-process
    /// hook, `body` runs as it is.
    // Cost: O(1) beyond `body`.
    pub(crate) fn at_parse_position<T>(&mut self, body: impl FnOnce(&mut Self) -> T) -> T {
        let Some(unit_file) =
            INLINE_HOOKS.with(|hooks| hooks.borrow().last().map(|hook| hook.unit_file))
        else {
            return body(self);
        };
        let _unit = crate::unit_source_file::ReplayUnitGuard::enter(unit_file);
        body(self)
    }

    /// The operator routines the unit's code around the innermost in-process
    /// hook's production declares (`InlineHook::unit_operators`): code a
    /// slang action builds from the unit's code at parse time applies them,
    /// as the unit's own parse of that code does (#20165). Empty outside a
    /// hook.
    // Cost: O(k), k = the operator routines.
    pub(crate) fn parse_position_operators() -> Vec<String> {
        INLINE_HOOKS.with(|hooks| {
            hooks
                .borrow()
                .last()
                .map(|hook| hook.unit_operators.clone())
                .unwrap_or_default()
        })
    }

    /// The declaration of `name` the innermost in-process hook's production
    /// stands in the scope of: the unit's source file and the declaring
    /// statement's start offset (ADR-19959 §7.2). `None` outside a hook of
    /// the program's parse, or when no enclosing scope declares `name`.
    // Cost: O(n) expected, n = length of `name`.
    pub(crate) fn parse_position_outer_var(name: &str) -> Option<(Symbol, u32)> {
        if !crate::runtime::compile_time_begin::is_program_parse() {
            return None;
        }
        INLINE_HOOKS.with(|hooks| {
            let hooks = hooks.borrow();
            let hook = hooks.last()?;
            Some((hook.unit_file?, *hook.outer_vars.get(name)?))
        })
    }

    /// Run `read`, a query of the unit's parser state, in the state of the unit
    /// whose production the innermost in-process hook runs (a `statement`
    /// action's `$*R.resolve-lexical`, ADR-21813 §2.2); outside a hook, in the
    /// parser state as it is.
    // Cost: O(1) beyond `read` (two swaps of the parser's thread-locals).
    pub(crate) fn in_unit_parse_state<T>(read: impl FnOnce() -> T) -> T {
        let unit_parse = INLINE_HOOKS.with(|hooks| {
            hooks
                .borrow_mut()
                .last_mut()
                .and_then(|hook| hook.unit_parse.take())
        });
        let Some(unit_parse) = unit_parse else {
            return read();
        };
        let host_parse = crate::parser::unit_state::suspend();
        drop(unit_parse);
        let answer = read();
        let unit_parse = crate::parser::unit_state::suspend();
        INLINE_HOOKS.with(|hooks| {
            if let Some(hook) = hooks.borrow_mut().last_mut() {
                hook.unit_parse = Some(unit_parse);
            }
        });
        drop(host_parse);
        answer
    }

    /// Answer a back-call of the innermost in-process hook: parse the core
    /// production `rule` at `pos` of the unit's text, in the unit's parser
    /// state. `None` when no in-process hook is running (the activation
    /// interpreter's host asks its parser over the channel).
    // Cost: the parser's own parse of the production.
    pub(super) fn in_process_back_call(
        &mut self,
        rule: &str,
        pos: usize,
        dynamics: BackCallDynamics,
    ) -> Option<HostAnswer> {
        let (back_call, unit_parse) = INLINE_HOOKS.with(|hooks| {
            let mut hooks = hooks.borrow_mut();
            let hook = hooks.last_mut()?;
            Some((hook.back_call, hook.unit_parse.take()))
        })?;
        // The hook's own parser state steps aside for the unit's.
        let host_parse = crate::parser::unit_state::suspend();
        drop(unit_parse);
        // A `use` in the production the parser reaches loads at parse time, in
        // this interpreter, as it would outside the hook.
        let loader: *mut dyn CompileTimeLoader = self as *mut Self;
        // SAFETY: `loader` comes from the live `&mut self`, which this function
        // does not use again until the guard is dropped below; the parse the
        // back-call runs reaches the interpreter only through the guard's
        // pointer (`compile_time_loader::with_loader`).
        crate::value::install_host_factory();
        let guard = unsafe { crate::compile_time_loader::LoaderGuard::push(loader) };
        // SAFETY: `back_call` is the live borrow of the innermost running
        // in-process hook (`run_in_process_slang_hook` pops its entry before
        // that borrow ends), and nothing else calls it meanwhile: a nested
        // hook pushes its own entry.
        let answer = unsafe { (*back_call)(rule, pos, dynamics) };
        drop(guard);
        // What the back-call parsed may have declared an operator.
        let unit_operators = crate::parser::visible_user_infix_subs();
        let unit_parse = crate::parser::unit_state::suspend();
        INLINE_HOOKS.with(|hooks| {
            if let Some(hook) = hooks.borrow_mut().last_mut() {
                hook.unit_parse = Some(unit_parse);
                hook.unit_operators = unit_operators;
            }
        });
        drop(host_parse);
        Some(answer)
    }
}
