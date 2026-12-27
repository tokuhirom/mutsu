use super::*;

pub(in crate::parser) fn set_quoted_newline(newline: &'static str) {
    SCOPES.with(|scopes| {
        if let Some(scope) = scopes.borrow_mut().last_mut() {
            scope.quoted_newline = Some(newline);
        }
    });
}

pub(in crate::parser) fn quoted_newline() -> &'static str {
    SCOPES.with(|scopes| {
        scopes
            .borrow()
            .last()
            .and_then(|scope| scope.quoted_newline)
            .unwrap_or("\n")
    })
}

/// Register a compile-time constant value (for resolving `<<$x>>` in operator names).
pub fn register_compile_time_constant(name: &str, value: String) {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let current = scopes
            .last_mut()
            .expect("scope stack should never be empty");
        current
            .compile_time_constants
            .insert(name.to_string(), value);
    });
}

/// Notes that the current scope declares a constant whose value the parse does
/// not know.
// Cost: O(1).
pub fn note_computed_constant() {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.computed_constant = true;
        }
    });
}

/// Whether a constant visible here may have a value the parse does not know.
// Cost: O(s), s = open scopes.
pub fn sees_computed_constant() -> bool {
    SCOPES.with(|s| s.borrow().iter().any(|scope| scope.computed_constant))
}

/// Register `name`, a constant whose value is the integer `value`, in the
/// current scope: the colon-pair value of an extended name may compute with it.
// Cost: O(|name|).
pub fn register_int_constant(name: &str, value: i64) {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let current = scopes
            .last_mut()
            .expect("scope stack should never be empty");
        current.int_constants.insert(name.to_string(), value);
    });
}

/// The integer a constant `name` visible here holds (see
/// [`register_int_constant`]).
// Cost: O(s), s = open scopes.
pub fn lookup_int_constant(name: &str) -> Option<i64> {
    SCOPES.with(|s| {
        s.borrow()
            .iter()
            .rev()
            .find_map(|scope| scope.int_constants.get(name).copied())
    })
}

/// Register `name`, a term constant holding the literal `value`, in the
/// current scope: a signature that names it takes that literal.
// Cost: O(|name| + v), v = size of the value.
pub fn register_literal_constant(name: &str, value: crate::ast::Literal) {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.literal_constants.insert(name.to_string(), value);
        }
    });
}

/// The literal a constant `name` visible here holds (see
/// [`register_literal_constant`]).
// Cost: O(s + v), s = open scopes, v = size of the value.
pub fn lookup_literal_constant(name: &str) -> Option<crate::ast::Literal> {
    SCOPES.with(|s| {
        s.borrow()
            .iter()
            .rev()
            .find_map(|scope| scope.literal_constants.get(name).cloned())
    })
}

/// Register `name`, a term constant whose initializer is the operator code
/// reference `op` (`&infix:<*>`), in the current scope (see
/// `LexicalScope::operator_constants`).
// Cost: O(|name| + |op|).
pub fn register_operator_constant(name: &str, op: String) {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let current = scopes
            .last_mut()
            .expect("scope stack should never be empty");
        current.operator_constants.insert(name.to_string(), op);
    });
}

/// The operator code reference a term constant `name` visible here holds
/// (see [`register_operator_constant`]).
// Cost: O(s), s = open scopes.
pub fn lookup_operator_constant(name: &str) -> Option<String> {
    SCOPES.with(|s| {
        s.borrow()
            .iter()
            .rev()
            .find_map(|scope| scope.operator_constants.get(name).cloned())
    })
}

/// Look up a compile-time constant by name.
pub fn lookup_compile_time_constant(name: &str) -> Option<String> {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        for scope in scopes.iter().rev() {
            if let Some(value) = scope.compile_time_constants.get(name) {
                return Some(value.clone());
            }
        }
        None
    })
}

/// Record the name text of one enum value (see `LexicalScope::enum_value_texts`).
/// Registered in the outermost scope, as the value's name is
/// (`register_user_enum_value`).
// Cost: O(1).
pub fn register_enum_value_text(name: &str, text: String) {
    SCOPES.with(|s| {
        if let Some(outermost) = s.borrow_mut().first_mut() {
            outermost.enum_value_texts.insert(name.to_string(), text);
        }
    });
}

/// The name text of an enum value whose declaration the parse has seen.
// Cost: O(s), s = enclosing scopes.
pub fn lookup_enum_value_text(name: &str) -> Option<String> {
    SCOPES.with(|s| {
        s.borrow()
            .iter()
            .rev()
            .find_map(|scope| scope.enum_value_texts.get(name).cloned())
    })
}

/// Every enum value text the parse has recorded, for a module scan to carry to
/// its importers.
// Cost: O(s + v), s = scopes, v = the recorded values.
pub fn enum_value_texts() -> Vec<(String, String)> {
    SCOPES.with(|s| {
        s.borrow()
            .iter()
            .flat_map(|scope| scope.enum_value_texts.iter())
            .map(|(name, text)| (name.clone(), text.clone()))
            .collect()
    })
}

/// Register a constant whose value is a list of colon pairs (`constant TAGS =
/// |(:a, :b)`), keyed by its name, with the pair keys an `is export(TAGS)`
/// trait reads as tags.
// Cost: O(k), k = the keys.
pub fn register_export_tag_constant(name: &str, keys: Vec<String>) {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.export_tag_constants.insert(name.to_string(), keys);
        }
    });
}

/// The pair keys of a colon-pair-list constant in scope (see
/// [`register_export_tag_constant`]).
// Cost: O(s + k), s = enclosing scopes, k = the keys.
pub fn lookup_export_tag_constant(name: &str) -> Option<Vec<String>> {
    SCOPES.with(|s| {
        s.borrow()
            .iter()
            .rev()
            .find_map(|scope| scope.export_tag_constants.get(name).cloned())
    })
}

/// Register a constant whose initializer is a static word list, keyed by the
/// name an enum body spells it with (see `LexicalScope::static_list_constants`).
/// Registered in the outermost scope, as the enum value names it feeds are
/// (`register_user_enum_value`): the unit's undeclared-name check reads an
/// enum's names after the parse, when only that scope is left.
// Cost: O(|name| + w), w = the words.
pub fn register_static_list_constant(name: &str, words: Vec<String>) {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().first_mut() {
            current
                .static_list_constants
                .insert(name.to_string(), words);
        }
    });
}

/// The words of a static-list constant in scope (see
/// [`register_static_list_constant`]).
// Cost: O(s + w), s = enclosing scopes, w = the words.
pub fn lookup_static_list_constant(name: &str) -> Option<Vec<String>> {
    SCOPES.with(|s| {
        s.borrow()
            .iter()
            .rev()
            .find_map(|scope| scope.static_list_constants.get(name).cloned())
    })
}

/// Check if a name was declared as a test assertion sub in any enclosing scope.
pub fn is_user_test_assertion_sub(name: &str) -> bool {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        scopes
            .iter()
            .rev()
            .any(|scope| scope.test_assertion_subs.contains(name))
    })
}

/// Check if the callable should carry test assertion caller-site metadata.
pub fn is_test_assertion_callable(name: &str) -> bool {
    TEST_ASSERTION_EXPORTS.contains(&name) || is_user_test_assertion_sub(name)
}

/// Push a new lexical scope (called when entering a `{ }` block).
pub fn push_scope() {
    SCOPES.with(|s| {
        let mut nested = s
            .borrow()
            .last()
            .map(LexicalScope::nested)
            .unwrap_or_default();
        // A routine or pointy body binds the signature just parsed.
        nested.begin_scope_vars = super::begin_scope_vars::take_pending_params_for_scope();
        // The scope opened right after a package declarator's path is pushed
        // is that package's body.
        nested.begin_scope_vars.package_body = super::take_package_body_next();
        s.borrow_mut().push(nested);
    });
}

/// Push a new lexical scope that binds no signature: a block parsed apart
/// from the unit it is nested in (`parse_nested_block_fragment`).
// Cost: O(1) besides cloning the enclosing scope's inherited state.
pub fn push_scope_without_params() {
    SCOPES.with(|s| {
        let nested = s
            .borrow()
            .last()
            .map(LexicalScope::nested)
            .unwrap_or_default();
        s.borrow_mut().push(nested);
    });
}

/// Record an anonymous state variable (`$`) as minted directly in the current
/// scope, so `take_anon_state_decls` can turn it into an implicit `state`
/// declaration when the enclosing block's statement list is complete.
pub fn record_anon_state_name(name: &str) {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.anon_states.push(name.to_string());
        }
    });
}

/// Forget the current scope's pending anonymous-state names from index `from`
/// on. A speculative probe parse (one whose result is discarded) calls this so
/// the names it minted do not become implicit `state` declarations.
// Cost: O(k), k = names dropped.
pub fn truncate_current_scope_anon_states(from: usize) {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.anon_states.truncate(from);
        }
    });
}

/// How many anonymous-state names the current scope has pending, so a caller can
/// tell which ones a nested parse added (see `current_scope_anon_state_names_from`).
pub fn current_scope_anon_state_count() -> usize {
    SCOPES.with(|s| s.borrow().last().map_or(0, |c| c.anon_states.len()))
}

/// The current scope's pending anonymous-state names from index `from` on.
pub fn current_scope_anon_state_names_from(from: usize) -> Vec<String> {
    SCOPES.with(|s| {
        s.borrow()
            .last()
            .map(|c| c.anon_states.get(from..).unwrap_or_default().to_vec())
            .unwrap_or_default()
    })
}

/// Take the current scope's pending anonymous-state names and turn each into an
/// implicit `state $__ANON_STATE#<id>__;` declaration.
///
/// In Raku a bare `$` IS a `state` variable of the block it appears in, so the
/// cell belongs to that block's *clone*: re-entering the enclosing scope
/// re-clones the block literal and the counter restarts (`for ^2 { say (map {
/// ++$ }, ^3).join(",") }` prints `1,2,3` twice), while iterations of one
/// execution share it (`for ^3 { print ++$ }` prints `1 2 3`). Declaring the
/// minted name as a real `state` hands all of that to the existing state
/// machinery — per-closure `scoped_state_key`, and `reset_state_locals_in_range`
/// for inline loop bodies — instead of a parallel mechanism that has to
/// re-derive clone identity from the routine stack.
pub fn take_anon_state_decls() -> Vec<crate::ast::Stmt> {
    let names = SCOPES.with(|s| {
        s.borrow_mut()
            .last_mut()
            .map(|current| std::mem::take(&mut current.anon_states))
            .unwrap_or_default()
    });
    names
        .into_iter()
        .map(crate::ast::anon_state::implicit_decl)
        .collect()
}

/// Prepend this scope's implicit anonymous-state `state` declarations to the
/// block's statement list. Call immediately before the matching `pop_scope`.
pub fn prepend_anon_state_decls(stmts: &mut Vec<crate::ast::Stmt>) {
    let decls = take_anon_state_decls();
    if !decls.is_empty() {
        stmts.splice(0..0, decls);
    }
}

/// [`prepend_anon_state_decls`] applied to a block parser's result, for the call
/// sites that hold a `PResult<'_, Vec<Stmt>>` between `push_scope` and
/// `pop_scope`. A failed parse drops the pending names with the popped scope.
pub fn finish_block_anon_states<T, E>(result: &mut Result<(T, Vec<crate::ast::Stmt>), E>) {
    if let Ok((_, stmts)) = result {
        prepend_anon_state_decls(stmts);
    }
}

/// Mark the current (innermost) scope as a routine body. Called by the
/// routine-declaration parsers right after they push the body's scope.
pub fn mark_current_scope_routine_body() {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.is_routine_body = true;
        }
    });
}

/// Whether the innermost open scope is a routine's body (see
/// [`mark_current_scope_routine_body`]).
// Cost: O(1).
pub(in crate::parser) fn current_scope_is_routine_body() -> bool {
    SCOPES.with(|s| {
        s.borrow()
            .last()
            .is_some_and(|current| current.is_routine_body)
    })
}

/// Whether a bare anonymous-state variable is inside a block nested below a
/// routine body. Such a block literal is cloned each time its enclosing
/// routine runs, so the state cell must be keyed to that routine invocation;
/// a bare `$` directly in the routine body intentionally persists across calls.
pub fn anon_state_is_per_call() -> bool {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        let Some(current) = scopes.last() else {
            return false;
        };
        !current.is_routine_body
            && scopes
                .iter()
                .rev()
                .skip(1)
                .any(|scope| scope.is_routine_body)
    })
}

/// Mark the current (innermost) scope as having `self` available. Called by
/// the method/submethod body parsers right after they push the body's scope.
/// Unlike `mark_current_scope_routine_body`, the flag this sets IS inherited
/// by every scope nested inside it (`push_scope` clones it), so a plain `sub`
/// declared anywhere inside a method body — directly or nested in further
/// blocks — sees `self` as available too, matching Raku's lexical rule.
pub fn mark_current_scope_self_available() {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.self_available = true;
        }
    });
}

/// Clear `self` availability in the current (innermost) scope. Called by the
/// class/role/grammar/package body parsers right after they push the body's
/// scope, so a plain `sub` declared directly in such a body does NOT inherit
/// `self` from an enclosing method even though it is lexically nested inside
/// it — a fresh package body has no `self` of its own.
pub fn clear_current_scope_self_available() {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.self_available = false;
        }
    });
}

/// Whether `self` is available in the current (innermost) lexical scope.
pub fn self_available() -> bool {
    SCOPES.with(|s| {
        s.borrow()
            .last()
            .map(|scope| scope.self_available)
            .unwrap_or(false)
    })
}

/// Pop the current lexical scope (called when leaving a `{ }` block).
pub fn pop_scope() {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        if scopes.len() > 1
            && let Some(scope) = scopes.pop()
        {
            scope.note_bound_names();
            if let Some(before) = scope.slang_hooks_before_use {
                restore_hooks(before);
            }
            if !scope.slang_declarators.is_empty() {
                for keyword in &scope.slang_declarators {
                    super::registry::unregister_declare_keyword(keyword);
                }
                // A memoized expression that read the keyword as a declarator must
                // not be replayed outside the scope.
                crate::parser::invalidate_term_memos();
            }
        }
    });
}

/// Note, in the current scope, the slang hooks as they stand now: a slang the
/// scope activates ends with it. Only the first activation of a scope records.
// Cost: O(h), h = registered hooks.
pub(in crate::parser) fn note_slang_activation_scope() {
    let before = hooks_snapshot();
    SCOPES.with(|s| {
        if let Some(scope) = s.borrow_mut().last_mut()
            && scope.slang_hooks_before_use.is_none()
        {
            scope.slang_hooks_before_use = Some(before);
        }
    });
}

/// Note, in the current scope, a package declarator a slang activated here added:
/// leaving the scope removes it, as rakudo's slang ends with the block holding
/// the `use` (EEL's `event`, #16888).
// Cost: O(1).
pub(in crate::parser) fn note_slang_declarator(keyword: &str) {
    SCOPES.with(|s| {
        if let Some(scope) = s.borrow_mut().last_mut() {
            scope.slang_declarators.push(keyword.to_string());
        }
    });
}

/// Enable the `no worries` lexical pragma in the current scope, suppressing
/// compiler "Potential difficulties" warnings for the rest of this scope and
/// any nested scopes.
pub fn suppress_worries() {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.worries_suppressed = true;
        }
    });
}

/// Re-enable compiler warnings in the current scope (`use worries`), undoing
/// an enclosing `no worries` for the rest of this scope and nested scopes.
pub fn restore_worries() {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.worries_suppressed = false;
        }
    });
}

/// Record `use experimental :cached` in the current scope, for the rest of it
/// and the scopes nested in it.
// Cost: O(1).
pub fn enable_experimental_cached() {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.experimental_cached = true;
        }
    });
}

/// Record `use experimental :will-complain`, as [`enable_experimental_cached`].
// Cost: O(1).
pub fn enable_experimental_will_complain() {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.experimental_will_complain = true;
        }
    });
}

/// Whether `use experimental :will-complain` is in effect in the current scope.
// Cost: O(1).
pub fn experimental_will_complain_enabled() -> bool {
    SCOPES.with(|s| {
        s.borrow()
            .last()
            .is_some_and(|scope| scope.experimental_will_complain)
    })
}

/// Whether `use experimental :cached` is in effect in the current scope.
// Cost: O(1).
pub fn experimental_cached_enabled() -> bool {
    SCOPES.with(|s| {
        s.borrow()
            .last()
            .is_some_and(|scope| scope.experimental_cached)
    })
}

/// Returns true when `no worries` is in effect in the current (innermost) scope.
pub fn worries_suppressed() -> bool {
    SCOPES.with(|s| {
        s.borrow()
            .last()
            .map(|scope| scope.worries_suppressed)
            .unwrap_or(false)
    })
}

/// Turn the `use trace` lexical pragma on or off (`no trace`) for the rest of
/// the current scope; nested scopes inherit it through `push_scope`.
pub(in crate::parser) fn set_trace_pragma(on: bool) {
    SCOPES.with(|s| {
        if let Some(current) = s.borrow_mut().last_mut() {
            current.trace_pragma = on;
        }
    });
}

/// Whether `use trace` is in effect in the current (innermost) scope.
pub(in crate::parser) fn trace_pragma_active() -> bool {
    SCOPES.with(|s| s.borrow().last().is_some_and(|scope| scope.trace_pragma))
}

/// Check if a function name was registered via `use` module import.
/// Searches all scopes from innermost to outermost.
pub fn is_imported_function(name: &str) -> bool {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        scopes
            .iter()
            .rev()
            .any(|scope| scope.imported_functions.contains(name))
    })
}

/// Register the exports of a `use` of `module` (see
/// [`super::register_module_exports_with_tags`]) and return the function names
/// it imported into the current scope. The statement keeps them
/// (`Stmt::Use::imports`) for a CHECK-time resolver that pushes this scope.
/// For a conditional `use` (`use Foo:if(EXPR)`) the parse cannot know the
/// BEGIN-time condition, so they stay registered for the rest of the parse,
/// and the statement keeps them as `Stmt::Use::if_imports` too so the
/// undeclared-routine check can discount them if the condition is False
/// (#10331).
// Cost: O(s + k), s = the module's export registration, k = names imported
// into the current scope so far.
pub(in crate::parser) fn register_use_exports(
    module: &str,
    import_tags: Option<&[String]>,
) -> Vec<String> {
    capture_imported_functions(|| super::register_module_exports_with_tags(module, import_tags))
}

/// The routines the scan of a `use`d module's source found, held back by
/// [`register_use_exports_deferring_routines`] until the parse knows whether
/// the module's loaded unit answers for them (ADR-17558 plan A.3).
pub(in crate::parser) struct DeferredScanRoutines(Option<super::module_exports::DeferredScan>);

impl DeferredScanRoutines {
    /// The routine names the scan found.
    // Cost: O(e), e = the routines.
    pub(in crate::parser) fn names(&self) -> Vec<String> {
        self.0
            .iter()
            .flat_map(|deferred| deferred.exports.iter())
            .map(|export| export.name.clone())
            .collect()
    }

    /// Register the routines in the current scope, as
    /// [`register_use_exports`] would have, and return the function names
    /// imported into it.
    // Cost: O(k + e * n), k = names imported into the scope so far,
    // e = the routines, n = built-in operator count.
    pub(in crate::parser) fn register(self) -> Vec<String> {
        match self.0 {
            Some(deferred) => {
                capture_imported_functions(|| super::module_exports::apply_deferred_scan(&deferred))
            }
            None => Vec::new(),
        }
    }
}

/// [`register_use_exports`] that holds back the routines the scan found:
/// returns the function names the rest of the registration imported and the
/// routines, which the caller registers with
/// [`DeferredScanRoutines::register`] unless the module's loaded unit
/// supplies them (ADR-17558 plan A.3).
// Cost: as [`register_use_exports`].
pub(in crate::parser) fn register_use_exports_deferring_routines(
    module: &str,
    import_tags: Option<&[String]>,
) -> (Vec<String>, DeferredScanRoutines) {
    let mut deferred = None;
    let names = capture_imported_functions(|| {
        deferred =
            super::module_exports::register_module_exports_deferring_routines(module, import_tags);
    });
    (names, DeferredScanRoutines(deferred))
}

/// Register what the unit a `use` of `module` loaded at parse time provides
/// (ADR-17558 §2.2), and return the function names it imported into the
/// current scope, as [`register_use_exports`] does for the scan.
// Cost: O(k) plus the registration, k = names imported into the scope so far.
pub(in crate::parser) fn register_loaded_use_exports(
    module: &str,
    import_tags: Option<&[String]>,
    site: u32,
) -> Vec<String> {
    capture_imported_functions(|| super::register_loaded_unit_facts(module, import_tags, site))
}

/// Register the routines a slang activation reported for its `use`
/// ([`super::maybe_activate_slang_use`]), returning the names imported.
// Cost: O(e * n), e = exported routines, n = built-in operator count.
pub(in crate::parser) fn register_activation_exports(
    exports: Vec<crate::compile_time_loader::LoadedExport>,
) -> Vec<String> {
    if exports.is_empty() {
        return Vec::new();
    }
    capture_imported_functions(|| super::module_exports::apply_loaded_exports(exports))
}

/// Run `register` (a `use`'s export registration) and return exactly the
/// function names it imported into the current scope, including ones an
/// earlier `use` had already imported there. Registration only ever inserts,
/// so it runs against an emptied set that is merged back afterwards.
// Cost: O(k), k = names imported into the current scope so far.
fn capture_imported_functions(register: impl FnOnce()) -> Vec<String> {
    let saved = SCOPES.with(|s| {
        std::mem::take(
            &mut s
                .borrow_mut()
                .last_mut()
                .expect("scope stack should never be empty")
                .imported_functions,
        )
    });
    register();
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let current = scopes
            .last_mut()
            .expect("scope stack should never be empty");
        let mut captured: Vec<String> = current.imported_functions.iter().cloned().collect();
        captured.sort();
        current.imported_functions.extend(saved);
        captured
    })
}

const TEST_ASSERTION_EXPORTS: &[&str] = &[
    "ok",
    "nok",
    "is",
    "isnt",
    "is-deeply",
    "is-approx",
    "cmp-ok",
    "isa-ok",
    "does-ok",
    "can-ok",
    "lives-ok",
    "dies-ok",
    "exits-ok",
    "eval-lives-ok",
    "eval-dies-ok",
    "throws-like",
    "fails-like",
    "pass",
    "flunk",
    "use-ok",
];
