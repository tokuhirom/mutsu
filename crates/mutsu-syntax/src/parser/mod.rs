mod broken_list;
pub mod comment_log;
pub mod core_type_fold;
mod dangling_prefix;
pub mod decl_doc;
mod expr;
pub(crate) use expr::precedence::operator_adverb::{RefuseLater, refusal_of_call};
mod fat_arrow;
mod fatal_worries;
pub mod static_outer_latch;
pub mod succeed_latch;
mod type_qualify;
pub use type_qualify::{UnitQualify, qualify_program as qualify_type_names};
// ADR-0033: `crate::whatever_curry::build_closure` (the WhateverCode closure
// construction that moved out of the parser) needs these priming-scope
// predicates, so re-export them at crate visibility without making the whole
// `expr` module (and its many `pub(in crate::parser)`-typed internals) public.
pub use expr::lower_composition;
pub use expr::precedence_meta_ops::infix_spelling_to_token;
pub use expr::{
    compound_source_primes, contains_whatever, contains_xx_with_bare_whatever, is_frozen_whatever,
    is_whatever, operator_call_operands, should_wrap_whatevercode,
};
pub use stmt::assign::normalize_comma_list_items;
pub use stmt::simple::{
    PREC_COMMA, lookup_custom_infix_precedence, source_has_no_precompilation, unit_sub_source,
};
// `but`-mixing a plain value composes an anonymous role at RUNTIME, and it must
// draw its `<anon|N>` id from the same counter the parser uses for a `role { }`
// literal (see `Interpreter::apply_single_mixin`).
pub use primary::consumed_len;
pub use primary::ident::fold_line_in_code_blocks;
pub use primary::ident::infix_after_listop::{error_behind_unknown_name, unknown_infix_word};
pub use primary::ident::slipped_control_stmt;
pub use primary::ident::{TEST_CALLSITE_LINE_KEY, callsite_line_arg, stamp_call_site_markers};
pub use primary::ident::{
    anon_method_expr, anon_method_expr_declared, is_synthetic_receiver, method_literal_params,
    names_receiver,
};
pub use primary::ident::{is_loop_control_label, loop_control_expr};
pub use primary::regex::{
    SubstFlags, match_adverb_exprs, parse_adverb_argument, regex_execution_value,
    rx_execution_value, subst_compound_rhs, subst_compound_thunk, subst_pattern_source,
};
pub use primary::string::{decode_q_regex_quote, decode_qq_regex_quote};
pub use primary::var::{
    fresh_anon_array_name, fresh_anon_state_name, is_identifier_spelling, is_pseudo_package,
};
pub use primary::{decimal_literal_value, numeric_literal_value};
pub use primary::{
    mark_anon_package_stmt, next_anon_class_name, next_anon_grammar_name, next_anon_role_name,
    prepend_does_header,
};
pub use second_term::end_of_text_before;
pub(crate) use stmt::class::nested_type_names;
pub use stmt::class::push_also_is_parent;
pub use stmt::class::{
    AlsoParent, role_parent_clauses, stmt_also_is, stmt_also_is_trait, stmt_also_parent,
    stmt_is_also_is_hidden, stmt_is_also_is_rw, take_package_also, written_also_traits,
};
pub use stmt::control::placeholder_loop_params;
pub use stmt::control::{FOR_UNPACK, FOR_UNPACK_ARRAY, indexed_unpack_name};
pub use stmt::decl::call_assign_invocant;
pub use stmt::decl::handle_specs_from_term;
pub use stmt::decl::leading_version_pragma_end;
pub use stmt::simple::begin_scope_multis::ScopeFamily;
pub use stmt::simple::superseded_declarator;
pub use stmt::simple::{
    CanonicalScans, ExportedVar, TEST_EXPORTS, canonical_export_scans, exports_unlisted_vars,
    scanned_exported_types, scanned_exported_vars, scanned_exported_vars_complete,
    scanned_hook_native_named_types, scanned_hook_reexport_type_keys, scanned_hook_type_keys,
};
pub use stmt::sub::placeholder_signature_exception;
pub use stmt::sub::{DEFERRED_NAME_MARK, resolve_deferred_name};
pub use stmt::sub::{INDIRECT_DECL_NAME, op_prec_trait};

/// Lowered RakuAST blocks need the same lexical user-sub view the parser had
/// while it rewrote syntax such as `emit` inside a `supply` body.
// Cost: O(1), excluding the closure.
pub fn with_rakuast_lexical_scope<T>(f: impl FnOnce() -> T) -> T {
    stmt::simple::push_scope();
    struct ScopeGuard;
    impl Drop for ScopeGuard {
        fn drop(&mut self) {
            stmt::simple::pop_scope();
        }
    }
    let guard = ScopeGuard;
    let result = f();
    drop(guard);
    result
}

/// Whether a `use` the lowering has reached imported the routine `name`.
// Cost: O(s + |name|), s = open parser scopes.
pub fn lowering_imported_routine(name: &str) -> bool {
    stmt::simple::is_imported_function(name)
}

/// Register a lexical code variable as the parser does before lowering the
/// following statements in the same RakuAST block.
// Cost: O(1).
pub fn register_rakuast_user_sub_binding(stmt: &crate::ast::Stmt) {
    match stmt {
        crate::ast::Stmt::VarDecl { name, .. } => {
            if let Some(name) = name.strip_prefix('&') {
                stmt::simple::register_user_sub(name);
            }
        }
        crate::ast::Stmt::SubDecl { name, .. } => {
            stmt::simple::register_user_sub(name.resolve().as_str());
        }
        // The operators a `use` imports are known to the parse that read the
        // `use`; a tree is never parsed, so lowering registers them again for
        // the statements after it.
        crate::ast::Stmt::Use {
            module,
            arg,
            tags,
            condition: None,
            ..
        } => {
            // `use lib` makes the modules after it findable.
            if module == "lib" {
                if let Some(arg) = arg {
                    stmt::simple::try_add_parse_time_lib_path(arg);
                }
                return;
            }
            let tags = (!tags.is_empty()).then_some(tags.as_slice());
            stmt::simple::register_use_exports(module, tags);
        }
        _ => {}
    }
}
mod enum_variables;
pub mod forward_code_vars;
pub mod helpers;
mod heredoc_hoist;
mod heredoc_readers;
mod heredoc_timing;
pub use helpers::split_angle_words;
mod class_body_vars;
pub mod infix_stopper;
pub mod later_vars;
pub(in crate::parser) mod memo;
pub(crate) mod module_files;
pub mod no_execute;
pub mod nqp_ops;
mod outer_redecl;
pub mod p6_frame_state;
pub use stmt::decl::typed_default_expr;
pub use stmt::decl::{ANON_SUBSET_PREFIX, mint_anon_subset_name};
pub mod expected_list;
mod parse_result;
mod pod_delimited;
pub(crate) use primary::string::split_top_level_commas;
mod primary;
mod quote_shadow;
mod quoted_char;
pub mod scope_pragma;
mod second_term;
mod sink_bodies;
mod sink_describe;
pub mod sink_warn;
pub mod soft_sorry;
mod stmt;
pub mod unit_prefix;
pub use stmt::control::rw_block_param;
pub use stmt::sub_param::make_param;

/// Validate one complete identifier using the parser's lexical grammar.
/// This does not parse expressions or execute code.
pub fn is_raku_identifier(input: &str) -> bool {
    stmt::parse_raku_ident(input).is_ok_and(|(rest, _)| rest.is_empty())
}
pub use expr::atomic_elem_update;
pub use expr::precedence::build_compound_assign_target_expr;
pub use outer_redecl::{
    find_scope_diagnostic, infix_after_routine_error, non_placeholder_error,
    qualified_rebind_error, scope_diagnostic_error, term_rebind_error,
};
pub use parse_result::PError;
pub use stmt::assign::DOTTY_ASSIGN_OP;
pub use stmt::class::token_body::finalize_anon_declarator_pattern;
pub use stmt::class::{inject_implicit_rule_ws, inject_separator_ws, role_type_param_names};
pub use stmt::control::check_signature;
pub use stmt::control::source_body::check as check_source_body;
/// The default the parser plants for a typed scalar attribute with no
/// initializer; the RakuAST lowering re-plants the same one.
pub use stmt::decl::attribute_type_seed;
pub use stmt::decl::default_decl_expr;
pub use stmt::decl::seed_type;
pub use stmt::simple::{
    is_user_declared_sub, is_user_declared_value_term, parse_scope_declares,
    visible_user_infix_subs,
};
pub use stmt::simple_expr_stmt::predicates::index_bind_target_is_immutable;

/// The compile-time value of a colon pair in a name, `("b")` or `["b"]`, as the
/// name spells it, after what follows it.
// Cost: O(n) besides a compile-time run of the value, n = the value's length.
pub(crate) fn name_colonpair_value(input: &str) -> Option<(&str, String)> {
    stmt::sub::parse_colonpair_paren_value(input)
}

/// Parse a regex callable's argument list without exposing the parser's
/// private diagnostic type to the source-level regex tree.
// Cost: O(n) in `input` plus the parse, n = its length (a rule body's text).
pub fn parse_regex_call_arg_list(input: &str) -> Option<(&str, Vec<crate::ast::Expr>)> {
    primary::parse_bounded_call_arg_list(input).ok()
}

mod noted_worries;
mod private_calls;
pub mod stmt_ending_brace;
pub mod term_boundary;
pub mod term_origins;
mod unclosed;
pub mod unit_layout;
mod unit_passes;
pub mod unit_revisions;
pub mod unit_state;
mod useless_has;
mod whenever_scope;
use std::sync::OnceLock;

thread_local! {
    static PARSER_NESTING: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// Bound parser recursion on threads without an armed native stack floor, and
/// use the real stack boundary where one is available.
pub(in crate::parser) struct NestingGuard;

impl NestingGuard {
    pub(in crate::parser) fn enter(
        input: &str,
    ) -> Result<Self, crate::parser::parse_result::PError> {
        const UNGUARDED_LIMIT: usize = 32;
        let too_deep = if crate::native_stack::stack_floor_armed() {
            crate::native_stack::headroom_exhausted()
        } else {
            PARSER_NESTING.with(|depth| depth.get() >= UNGUARDED_LIMIT)
        };
        if too_deep {
            return Err(crate::parser::parse_result::PError::raw(
                format!(
                    "FATAL:X::AdHoc: {}",
                    crate::native_stack::DEEP_RECURSION_MESSAGE
                ),
                Some(input.len()),
            ));
        }
        PARSER_NESTING.with(|depth| depth.set(depth.get() + 1));
        Ok(Self)
    }
}

impl Drop for NestingGuard {
    fn drop(&mut self) {
        PARSER_NESTING.with(|depth| depth.set(depth.get() - 1));
    }
}

/// Prefix of the emitter parameter `supply { … }` lowers to (see
/// `rakuast::supply_lower::supply_method_call`). It is what identifies a
/// supply-block body after parsing — both for the out-of-scope `whenever` check
/// and for `CompiledCode::is_supply_block_body`.
pub const SUPPLY_EMITTER_PREFIX: &str = "__mutsu_supply_emitter_";

pub use primary::ident::anon_sub::invocant_param_def;
pub use primary::var::is_known_word_infix;

pub fn is_imported_function(name: &str) -> bool {
    stmt::simple::is_imported_function(name)
}

/// The key of a dynamic variable named `name` (`$*X`, `%*ENV`), in any of
/// the spellings the tree uses (`*X`, `$*X`, `%*ENV`), with its sigil: `None`
/// for any other name.
// Cost: O(m), m = length of `name`.
pub fn dynamic_var_key(name: &str) -> Option<String> {
    match name.as_bytes() {
        [b'*', _, ..] => Some(format!("${name}")),
        [b'$' | b'@' | b'%' | b'&', b'*', _, ..] => Some(name.to_string()),
        _ => None,
    }
}

/// Whether the unit being parsed declares `name` at the parse position (a
/// routine, a type, an enum value, a term), apart from what it imports.
// Cost: O(s), s = enclosing parse scopes.
/// See `stmt::simple::visible_scope_vars`.
// Cost: O(v), v = variable declarations of the enclosing scopes.
pub fn visible_scope_vars() -> std::collections::HashMap<String, u32> {
    stmt::simple::visible_scope_vars()
}

pub fn unit_declares_name(name: &str) -> bool {
    stmt::simple::is_declared_symbol_name(name)
}

/// Whether a scope open at the parse position binds the term `name`, which
/// `MY::name` finds (a sigilless variable, constant, type or enum value).
// Cost: O(s), s = open scopes.
pub fn binds_term_name(name: &str) -> bool {
    stmt::simple::binds_term_name(name)
}

pub use stmt::simple::begin_scope_vars::{ScopeVarReach, package_body_scope_var};

/// The name and type of the typed variable a bare `BEGIN my T $x = EXPR`
/// declares, when the declaration is plain but for its type (ADR-20414).
// Cost: O(t), t = length of the type name, besides a copy of `stmt`.
pub fn begin_declared_typed_var(stmt: &crate::ast::Stmt) -> Option<(String, String)> {
    stmt::simple::begin_at_parse::begin_declared_typed_var(stmt)
}

/// Whether the unit being parsed declares the variable `name` (the
/// compiler's name: `x`, `@a`) in a top-level statement finished before the
/// parse position, at any depth (ADR-18342 D2).
// Cost: O(1).
pub fn unit_declares_var(name: &str) -> bool {
    stmt::simple::unit_declares_var(name)
}

/// Whether the unit being parsed has declared nothing so far: no variable,
/// routine, type or other named symbol in its finished top-level statements.
// Cost: O(1).
pub fn unit_declares_nothing() -> bool {
    stmt::simple::unit_declares_nothing()
}

/// Whether every name the unit being parsed has declared so far exists at
/// parse time in its unit pad, the packages among them once `composed` says
/// the parse composed them (ADR-20414 A2).
// Cost: O(t), t = the packages the unit declared.
pub fn unit_pad_models_declarations(composed: &dyn Fn(&str) -> bool) -> bool {
    stmt::simple::unit_pad_models_declarations(composed)
}

/// The stub packages the unit being parsed declared so far by a statically
/// named top-level `require` (ADR-20414 A2).
// Cost: O(r), r = those packages.
pub fn unit_require_stubs() -> Vec<String> {
    stmt::simple::unit_require_stubs()
}

/// The parse-composed lexical classes the open scopes make visible at the
/// parse position, by name, with their declaration-site keys (see
/// `stmt::simple::scope_lexical_types`).
// Cost: O(n), n = names the open scopes bind.
pub fn scope_lexical_types() -> Vec<(String, String)> {
    stmt::simple::scope_lexical_types()
}

/// The type names composing the class `decl` resolves in the scope around it
/// (see `stmt::simple::composed_type_names`).
// Cost: O(n), n = size of the declaration.
pub fn composed_type_names(decl: &crate::ast::Stmt) -> Vec<String> {
    stmt::simple::composed_type_names(decl)
}

/// The `&`-sigiled variables and parameters of the open scopes (see
/// `stmt::simple::scope_code_var_names`).
// Cost: O(v), v = variables and parameters of the open scopes.
pub fn scope_code_var_names() -> Vec<String> {
    stmt::simple::scope_code_var_names()
}

/// See `stmt::simple::parsing_packages`.
// Cost: O(d²), d = enclosing package depth.
pub fn parsing_packages() -> Vec<(String, String)> {
    stmt::simple::parsing_packages()
}

/// See `stmt::simple::parsing_package_scope`.
// Cost: O(d), d = enclosing package depth.
pub fn parsing_package_scope() -> Option<String> {
    stmt::simple::parsing_package_scope()
}

pub use stmt::simple::UnitNames;

/// What the unit being parsed has declared so far that a `BEGIN` may reach by
/// name: a copy, for code that asks while the parse is suspended
/// ([`unit_state::suspend`]).
// Cost: O(n), n = the names [`UnitNames`] holds.
pub fn unit_names() -> UnitNames {
    stmt::simple::unit_names()
}

/// Whether the unit being parsed provides `name` at the parse position: it
/// declares it (a routine, a type, an enum value, a term) or a `use` before it
/// imports it. A parse-time `BEGIN` that names one is left to the prologue
/// (ADR-17558 slice 5): none of them is bound before the unit's frame exists.
// Cost: O(s), s = enclosing parse scopes.
pub fn unit_provides_name(name: &str) -> bool {
    stmt::simple::is_declared_symbol_name(name) || stmt::simple::is_imported_function(name)
}

/// The package a statement at the parse position stands in (see
/// `stmt::simple::statement_package`); `None` at the top level.
// Cost: O(d), d = enclosing package depth.
pub fn statement_package_name() -> Option<String> {
    stmt::simple::statement_package()
}

/// See `stmt::simple::scanned_module_value_terms`.
pub fn scanned_module_value_terms(path: &std::path::Path) -> Option<Vec<String>> {
    stmt::simple::scanned_module_value_terms(path)
}

/// See `stmt::simple::source_declares_export_hook`.
pub fn source_declares_export_hook(source: &str) -> bool {
    stmt::simple::source_declares_export_hook(source)
}

pub fn imported_type_constant_names() -> Vec<String> {
    stmt::simple::imported_type_constant_names()
}

#[doc(hidden)]
pub use stmt::simple::MATH_CONSTANTS;

/// See [`stmt::simple::names_math_constant`].
// Cost: O(1).
pub fn names_math_constant(name: &str) -> bool {
    stmt::simple::names_math_constant(name)
}

pub fn imported_value_term_names() -> Vec<String> {
    stmt::simple::imported_value_term_names()
}

/// Parse a quote body under `qq` (double-quote) interpolation rules: variables
/// with their postcircumfixes, embedded `{ ... }` code blocks, and the full
/// backslash-escape set.
///
/// This is the single implementation of that grammar. A construct that Raku
/// specifies as `qq`-quoted but that is not lexically a `"..."` literal — a
/// heredoc body, an `s///` replacement — must route through here rather than
/// grow its own partial interpolator.
pub fn interpolate_qq_content(content: &str) -> Result<crate::ast::Expr, ParseFailure> {
    primary::quote_adverbs::process_content_with_flags(
        content,
        &primary::quote_adverbs::QuoteFlags::qq_double(),
    )
    .map_err(|mut error| {
        // `content` is a copy: a place in it is no place in the source.
        error.remaining_len = None;
        render_parse_error(content, error)
    })
}

/// Parse a heredoc body string as an interpolated (qq-style) string expression.
/// Used by the compiler to defer heredoc interpolation to compile time.
pub fn interpolate_heredoc_content(content: &str) -> Result<crate::ast::Expr, ParseFailure> {
    interpolate_qq_content(content)
}

/// The colonpair a statement-level constant pair was written as (`:a(7)`,
/// `:a`, `:!a`, `:7a`), parsed again from the source text
/// `wrap_colonpair_sink_source` kept for its sink warning: the RakuAST
/// boundary shows the written `ColonPair` form, not the folded `Pair`.
/// `None` when `source` is not exactly one colonpair.
// Cost: O(n), n = length of `source`.
pub fn colonpair_source_expr(source: &str) -> Option<crate::ast::Expr> {
    match primary::colonpair_expr(source) {
        Ok((rest, expr)) if rest.trim().is_empty() => Some(expr),
        _ => None,
    }
}

/// The colonpairs of a written variable name (`:foo<g h>` of
/// `$today:foo<g h>`, `:<home>` of `@take-me:<home>`), or `None` when the
/// name has none. The sigil, the twigil and a `::`-qualified identifier come
/// first; the colonpairs start at the first single `:`.
// Cost: O(n), n = length of `written`.
pub fn written_name_colonpairs(written: &str) -> Option<&str> {
    let bytes = written.as_bytes();
    let at = (1..bytes.len())
        .find(|&i| bytes[i] == b':' && bytes.get(i + 1) != Some(&b':') && bytes[i - 1] != b':')?;
    Some(&written[at..])
}

/// `stem` followed by the canonical spelling of the colonpairs `source` starts
/// with (`:foo«a b»` canonicalizes to `:foo<a b>`), and the text after them:
/// the variable-name rule of the parser.
// Cost: O(n), n = length of `source`.
pub fn canonical_name_colonpairs(source: &str, stem: String) -> (&str, String) {
    match stmt::declared_name_colonpairs(source, stem.clone()) {
        Ok(done) => done,
        Err(_) => (source, stem),
    }
}

/// A term parsed again from its source text (`<< :a b >>` as written), or
/// `None` unless `source` is exactly one term.
// Cost: O(n), n = length of `source`.
pub fn term_expr(source: &str) -> Option<crate::ast::Expr> {
    let (rest, expr) = primary::primary(source).ok()?;
    rest.trim().is_empty().then_some(expr)
}

/// The colonpairs of an extended name, parsed again from their source text
/// (as [`written_name_colonpairs`] kept it) the way a `.AST` parse reads them:
/// `:foo<g h>` is a colonpair, a key-less `:<home>` / `:«home»` / `:['home']`
/// is the quote alone. `None` when `source` is not a sequence of colonpairs.
// Cost: O(n), n = length of `source`.
pub fn name_colonpair_exprs(source: &str) -> Option<Vec<crate::ast::Expr>> {
    let mut rest = source;
    let mut pairs = Vec::new();
    while !rest.is_empty() {
        let after = rest.strip_prefix(':')?;
        let (r, expr) = if let Some(r) = after.strip_prefix("<>") {
            // `&infix:<>`: the quote of an empty string, not an empty list.
            (r, primary::primary("''").ok()?.1)
        } else if after.starts_with(['<', '\u{00AB}', '[']) {
            primary::primary(after).ok()?
        } else {
            primary::colonpair_expr(rest).ok()?
        };
        if r.len() >= rest.len() {
            return None;
        }
        pairs.push(expr);
        rest = r;
    }
    Some(pairs)
}

pub use stmt::simple::RECOGNIZED_PRODUCTION_OVERRIDES;
pub use stmt::simple::{COMP_LANG_CLASS, LANG_ACTIVATIONS_ATTR, SlangUseSpec, set_slang_preseed};
/// Slang activation surface for the runtime (ADR-0026): the runtime's
/// `$*LANG.define_slang` maps overridden grammar-rule names onto these
/// parser modes.
#[doc(hidden)]
pub use stmt::simple::{CallerOperators, CallerTypes};
pub use stmt::simple::{apply_slang_overrides, set_l10n_preseed, slang_modes};

pub use stmt::simple::{
    run_slang_action, run_slang_action_at, slang_action_activator, slang_action_rule,
    slang_hook_rule, slang_host_wrapped_rule, slang_lexeme_rule, slang_overrides_action,
    slang_wrapper_rule,
};

pub use stmt::simple::{
    parse_slang_arglist, parse_slang_for_expr, parse_slang_pointy_block,
    parse_slang_shim_production, parse_slang_signature, parse_slang_statementlist,
    parse_slang_trait, parse_slang_variable,
};

/// The module search paths a parse-time slang activation must run under — the
/// paths this parse itself resolves `use` against.
pub fn parser_lib_paths_for_slang() -> Vec<String> {
    stmt::simple::parser_lib_paths()
}

/// The unit's current L10N vocabulary, for save/restore around a sub-parse that
/// installs one of its own.
pub fn l10n_vocabulary_for_restore() -> Option<std::rc::Rc<stmt::simple::L10nVocabulary>> {
    stmt::simple::l10n_vocabulary_snapshot()
}

/// Restore both halves of the slang state saved before a sub-parse.
pub fn restore_slang_state(
    modes: stmt::simple::SlangModes,
    vocabulary: Option<std::rc::Rc<stmt::simple::L10nVocabulary>>,
) {
    stmt::simple::set_slang_modes(modes);
    stmt::simple::set_l10n_vocabulary(vocabulary);
}
/// Re-exported crate-wide for the same twin: an imported `constant` may be a
/// type alias, which only the runtime can tell (#11706).
pub use stmt::simple::is_imported_value_term;
/// Re-exported crate-wide (not just within `parser`) so the compiler's
/// `is_definite_return_spec` twin can consult the same parse-time enum-value
/// registry (#8022) without interpreter access.
pub use stmt::simple::is_user_declared_enum_value;
/// Re-exported crate-wide for the same reason: the compiler's
/// `is_definite_return_spec` twin must also recognize a lowercase-named user
/// `subset` (or class/role/grammar/enum) as a type constraint rather than a
/// definite return value, independent of runtime sub-hoisting order (#8657).
pub use stmt::simple::is_user_declared_type;
pub use stmt::simple::module_declared_types;
pub use stmt::simple::{DeclaredNameKind, declared_name_kind, term_keywords_shadowable};
pub(in crate::parser) use stmt::simple::{InstalledName, exported_under, installed_by, of_package};

/// Snapshot parse-time type facts that affect compiling a module's cached AST.
/// The parser normally leaves these in its thread-local scope; precompilation
/// must persist and replay them when it skips the parse.
pub fn cached_type_names() -> (Vec<String>, Vec<String>, Vec<String>) {
    stmt::simple::cached_type_names()
}

/// The parser scopes of the unit that loads a module, set aside while the
/// module is parsed ([`set_aside_unit_scopes`]).
pub struct UnitScopes(Vec<stmt::simple::LexicalScope>);

/// Set the current unit's scopes aside for the parse of a module it loads
/// once its own parse is over (a `use Test` that a `CHECK` phaser needs): that
/// parse starts from fresh scopes and leaves its own behind, and `$*CU` still
/// asks the unit's which names are types.
// Cost: O(1).
pub fn set_aside_unit_scopes() -> UnitScopes {
    UnitScopes(stmt::simple::take_scopes())
}

/// Put the scopes [`set_aside_unit_scopes`] took back.
// Cost: O(1), plus the drop of the module's scopes.
pub fn put_back_unit_scopes(scopes: UnitScopes) {
    stmt::simple::restore_scopes(scopes.0);
}

/// Replay parse-time type facts captured with a cached module AST.
pub fn replay_cached_type_names(
    type_names: &[String],
    enum_type_names: &[String],
    enum_value_names: &[String],
) {
    for name in type_names {
        stmt::simple::register_imported_type(name);
    }
    for name in enum_type_names {
        stmt::simple::register_imported_enum_type(name);
    }
    for name in enum_value_names {
        stmt::simple::register_user_enum_value(name);
    }
}
pub use stmt::simple::{
    clear_parser_lib_paths, set_parser_lib_paths, set_parser_lib_paths_with_bundle,
    set_parser_module_unit, set_parser_preload_modules, set_parser_program_path,
    set_parser_source_file,
};

pub use expr::precedence::{assign_to_target_expr, single_target_list_lvalue_expr};
pub use expr::wrap_finished_expr;
pub use stmt::simple_expr_stmt::lvalue::method_lvalue_target_name;

/// `expr`, with an assignment a `.AST` parse kept in its RakuAST shape
/// lowered to the executable shape the parser builds otherwise. For a parser
/// pass that reads that shape and has not moved to the typed node yet
/// (ADR-10723 Stage 2, #14948).
// Cost: O(n), n = size of a kept assignment; O(1) otherwise.
pub fn lowered_assignment(expr: crate::ast::Expr) -> crate::ast::Expr {
    match expr {
        crate::ast::Expr::Ast(node) => match *node {
            crate::ast::parsed::ParsedExpr::Assign(a) => crate::rakuast::lower_expression_assign(a),
            // A kept compound assignment passed the target check when it was
            // built, so lowering it cannot fail.
            crate::ast::parsed::ParsedExpr::CompoundAssign(a) => {
                stmt::assign::lower_compound_expression(a)
                    .expect("a kept compound assignment lowers")
            }
            other => crate::ast::Expr::Ast(Box::new(other)),
        },
        other => other,
    }
}
pub use expr::precedence_meta_ops::negated_glyph_relation;
/// Lower a deferred `Expr::Feed` node into its executable (sink-call) form.
/// Re-exported for the compiler's `Expr::Feed` arm.
pub use primary::misc::signature_literal_expr;
pub use stmt::assign::written_assignment;
pub use stmt::simple::{
    fold_use_lib_path, parser_lib_paths_unchanged, register_module_exports_with_tags,
    try_add_parse_time_lib_path, use_lib_args,
};
pub use stmt::simple_expr_stmt::lvalue::{bind_source_metadata_expr, index_bind_expr};
pub use stmt::sub::is_builtin_param_trait;

/// Descend a feed chain to its textually-leftmost operand slot — for splitting a
/// declaration/assignment that binds tighter than the feed.
pub use expr::precedence::{
    feed_leftmost_operand_mut, lift_declared_infixes, lift_feed_in_list, lift_loose_infixes,
    list_or_feed,
};

pub use stmt::decl::{
    enum_value_names, enum_value_names_are_complete, enum_variants_from_body,
    is_supported_variable_trait,
};

pub(crate) use primary::var::unit_constant as compiler_constant;

pub fn current_language_version() -> String {
    stmt::simple::current_language_version()
}

/// `current_language_version().starts_with(prefix)` without the `String` clone —
/// for VM hot paths. See the implementation's doc comment.
pub fn current_language_version_starts_with(prefix: &str) -> bool {
    stmt::simple::current_language_version_starts_with(prefix)
}

/// The language revision (`6.c`, `6.d`, `6.e`) a `use v6.x` statement selects,
/// for code compiled after the parse that read the statement.
// Cost: O(1).
pub fn language_version_of_use(stmt: &Stmt) -> Option<String> {
    let Stmt::LanguageVersion { version } = stmt else {
        return None;
    };
    Some(stmt::decl::normalize_language_version(&format!(
        "v{version}"
    )))
}

pub fn set_current_language_version(version: &str) {
    stmt::simple::set_current_language_version(version);
}

use std::cell::RefCell;

use crate::ast::Stmt;
use crate::ast::parse_failure::ParseFailure;
use crate::ast::parse_failure::RuntimeErrorCode;

thread_local! {
    /// Collected parse warnings, tagged with the source file being parsed at
    /// the moment each was raised (`parser_source_file()`, see
    /// `add_parse_warning`). The tag lets callers deduplicate a warning that
    /// was surfaced by more than one parse of the same source (e.g. a
    /// module's export scan followed by its run-time load) without
    /// conflating it with an unrelated warning that happens to share the
    /// same message text in a different file.
    static PARSE_WARNINGS: RefCell<Vec<(Option<String>, String)>> =
        const { RefCell::new(Vec::new()) };
    /// 1-based line numbers of detected VCS conflict markers (`<<<<<<<` blocks).
    static VCS_CONFLICT_MARKERS: RefCell<Vec<i64>> = const { RefCell::new(Vec::new()) };
    /// When set, the next `parse_program` call treats the unit's final
    /// statement as a value (return) position, not sink context — the EVAL /
    /// EVALFILE semantics, where the last expression is the EVAL's result.
    /// Consumed (reset to false) by that call, so nested parses (e.g. a `use`
    /// inside the EVAL'd code) fall back to mainline sink semantics.
    static EVAL_VALUE_TAIL: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };

    /// Set by [`set_eval_experimental`] and consumed by the next parse.
    static EVAL_EXPERIMENTAL: std::cell::Cell<ExperimentalTraits> =
        const { std::cell::Cell::new(ExperimentalTraits::NONE) };
    /// Set by [`set_eval_outside_classes`] and consumed by the next parse.
    static EVAL_OUTSIDE_CLASSES: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    /// Set by [`set_eval_takes_no_methods`] and consumed by the next parse.
    static EVAL_TAKES_NO_METHODS: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    /// The packages the caller of the `EVAL` being parsed knows
    /// ([`set_eval_packages`]).
    static EVAL_PACKAGES: std::cell::RefCell<Option<Vec<String>>> =
        const { std::cell::RefCell::new(None) };
    /// When set, the next `parse_program` call skips the sink-context warning
    /// pass entirely. Armed by [`parse_fragment`] for a run-time re-parse of an
    /// expression *fragment* (a role type argument, ...): such a fragment is
    /// not a compilation unit, so its statements are not in mainline sink
    /// context and must never raise a "Useless use of ..." warning.
    static SUPPRESS_SINK_WARNINGS: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    /// Armed by [`parse_nested_block_fragment`]: the scope state the next
    /// `parse_program` starts from instead of a fresh unit's.
    static INHERITED_SCOPES: RefCell<Option<InheritedScopes>> = const { RefCell::new(None) };
    /// Whether the innermost fragment parse in progress is a block nested in
    /// the unit being parsed ([`parse_nested_block_fragment`]), which is part
    /// of that unit, not a run-time fragment.
    static IN_BLOCK_FRAGMENT: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Whether the `parse_program` about to start is a [`parse_nested_block_fragment`]'s,
/// which keeps the enclosing unit's parse-time `BEGIN` state.
// Cost: O(1).
pub(in crate::parser) fn inherits_enclosing_unit() -> bool {
    INHERITED_SCOPES.with(|slot| slot.borrow().is_some())
}

/// Whether the innermost fragment parse in progress is a block nested in the
/// unit being parsed (a regex code block's body): a `BEGIN` in it is the
/// unit's, nested in a scope (#20166).
// Cost: O(1).
pub(in crate::parser) fn in_block_fragment_parse() -> bool {
    in_fragment_parse() && IN_BLOCK_FRAGMENT.with(std::cell::Cell::get)
}

/// Arm the value-tail sink semantics for the next `parse_program` call (see
/// `EVAL_VALUE_TAIL`).
///
/// Also used by the REPL: a REPL line's final statement is the line's displayed
/// value, exactly like EVAL's, so `1 + 2 * 3` at the prompt is not sink context
/// and must not warn (rakudo's REPL does not).
pub fn set_eval_value_tail() {
    EVAL_VALUE_TAIL.with(|f| f.set(true));
}

/// Say that the `EVAL` whose code the next parse reads is written outside every
/// class, role and grammar, so a private call there names no package.
// Cost: O(1).
pub fn set_eval_outside_classes() {
    EVAL_OUTSIDE_CLASSES.with(|f| f.set(true));
}

/// Tell the next parse, that of an `EVAL`, the packages its caller knows. A
/// lexical one may keep its declaration id (`P\0<id>`).
// Cost: O(1).
pub fn set_eval_packages(packages: Vec<String>) {
    EVAL_PACKAGES.with(|p| *p.borrow_mut() = Some(packages));
}

/// Whether the caller of the `EVAL` being parsed knows the package `name`; also
/// true when nobody told.
// Cost: O(p), p = the packages.
fn eval_caller_knows_package(name: &str) -> bool {
    EVAL_PACKAGES.with(|p| {
        p.borrow().as_ref().is_none_or(|known| {
            known
                .iter()
                .any(|known| known.split('\0').next() == Some(name))
        })
    })
}

/// Say that a method the next parse's `EVAL` declares goes to no class: the
/// `EVAL` is not in the body of one.
// Cost: O(1).
pub fn set_eval_takes_no_methods() {
    EVAL_TAKES_NO_METHODS.with(|f| f.set(true));
}

/// The experimental traits a unit may use without a `use experimental` of its
/// own.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct ExperimentalTraits {
    pub cached: bool,
    pub will_complain: bool,
}

impl ExperimentalTraits {
    pub const NONE: Self = Self {
        cached: false,
        will_complain: false,
    };
}

/// Give the unit the next parse reads the experimental traits that are in
/// effect where its `EVAL` or `.AST` is written.
// Cost: O(1).
pub fn set_eval_experimental(traits: ExperimentalTraits) {
    EVAL_EXPERIMENTAL.with(|f| f.set(traits));
}

/// Consume the value-tail flag (one-shot).
fn take_eval_value_tail() -> bool {
    EVAL_VALUE_TAIL.with(|f| f.replace(false))
}

/// Consume the sink-warning suppression flag (one-shot).
fn take_suppress_sink_warnings() -> bool {
    SUPPRESS_SINK_WARNINGS.with(|f| f.replace(false))
}

/// [`parse_fragment_unfinalized`] of `input`, a copy of the unit's text
/// starting at unit offset `unit_offset`: every position the parse records
/// (statement, routine, package, parameter and block ranges) is the unit's,
/// as the RakuAST origin passes that parse a fragment again need it.
// Cost: O(n), n = length of `input`, plus the parse.
pub fn parse_fragment_at(
    input: &str,
    unit_offset: usize,
) -> Result<(Vec<Stmt>, Option<String>), ParseFailure> {
    primary::lend_span_base(Some(unit_offset));
    let result = parse_fragment_unfinalized(input);
    primary::clear_span_base();
    result
}

/// [`parse_fragment`] for a block nested in the unit being parsed — a regex
/// code block's body (`{ ... }`, `<?{ ... }>`), which the regex parser hands
/// over as a separate string. Unlike a run-time fragment, the block is lexically
/// inside the enclosing unit, so its parse starts from the enclosing scope stack
/// (declared subs, types, terms, the package path and language revision) rather
/// than from a fresh unit's: `dec ~$/` must parse as the listop call
/// `dec(~$/)` when `sub dec` is declared outside the regex (#11616).
///
/// With `unit_offset` (the body's offset in the enclosing unit's text), its
/// statement attempts are recorded in that unit's numbering for `use trace`.
pub fn parse_nested_block_fragment(
    input: &str,
    unit_offset: Option<usize>,
) -> Result<(Vec<Stmt>, Option<String>), ParseFailure> {
    if let Some(offset) = unit_offset {
        primary::fragment_attempts::lend_attempts(offset);
        primary::lend_line_base(offset);
    }
    // The body is a copy of the unit's text: its positions are the unit's,
    // or, where the copy's place is not known, not recorded.
    primary::lend_span_base(unit_offset);
    INHERITED_SCOPES.with(|slot| {
        *slot.borrow_mut() = Some(InheritedScopes {
            scopes: stmt::simple::snapshot_scopes(),
            package_path: stmt::simple::snapshot_package_path(),
            language_version: stmt::simple::current_language_version(),
        });
    });
    // The block's statements keep their RakuAST shape like the rest of the
    // unit's (ADR-10723 Stage 2): the conversion reads them.
    let result = parse_fragment_unfinalized(input);
    // `parse_program` consumes the slot; clear it in case it bailed out first.
    INHERITED_SCOPES.with(|slot| slot.borrow_mut().take());
    if unit_offset.is_some() {
        primary::fragment_attempts::clear_lent_attempts();
    }
    primary::clear_line_base();
    primary::clear_span_base();
    result
}

/// Open the scope of the names a pattern of the unit declares.
// Cost: as `push_scope_without_params`.
pub(crate) fn push_pattern_scope() {
    stmt::simple::push_scope_without_params();
}

/// Close what [`push_pattern_scope`] opened.
pub(crate) fn pop_pattern_scope() {
    stmt::simple::pop_scope();
}

/// Register the terms that `body`, a declaration in a pattern, declares for
/// the code after it.
// Cost: O(n), n = the statements of `body`.
pub(crate) fn register_pattern_terms(body: &[Stmt]) {
    for name in body
        .iter()
        .flat_map(crate::rakuast::shadowed_terms::declared_terms)
    {
        stmt::simple::register_sigilless_variable(name);
    }
}

/// The enclosing unit's parser scope state a [`parse_nested_block_fragment`]
/// starts from.
struct InheritedScopes {
    scopes: Vec<stmt::simple::LexicalScope>,
    package_path: Vec<stmt::simple::PackageLevel>,
    language_version: String,
}

/// The parse-level thread-locals of this module, for [`unit_state::suspend`].
// Cost: O(1).
fn suspend_unit_state(unit: &mut unit_state::SuspendedUnit) {
    unit.take_cell(&PARSER_NESTING, 0);
    unit.take(&PARSE_WARNINGS, Vec::new());
    unit.take(&VCS_CONFLICT_MARKERS, Vec::new());
    unit.take_cell(&EVAL_VALUE_TAIL, false);
    unit.take_cell(&EVAL_OUTSIDE_CLASSES, false);
    unit.take_cell(&EVAL_TAKES_NO_METHODS, false);
    unit.take(&EVAL_PACKAGES, None);
    unit.take_cell(&EVAL_EXPERIMENTAL, ExperimentalTraits::NONE);
    unit.take_cell(&SUPPRESS_SINK_WARNINGS, false);
    unit.take(&INHERITED_SCOPES, None);
    unit.take_cell(&FRAGMENT_DEPTH, 0);
    unit.take_cell(&IN_BLOCK_FRAGMENT, false);
    unit.take_cell(&REGEX_CODE, false);
}

/// Install the scope state [`parse_nested_block_fragment`] armed, if any
/// (one-shot: a parse nested inside the fragment starts fresh).
// Cost: O(s), s = the inherited scopes.
fn apply_inherited_scopes() {
    let Some(inherited) = INHERITED_SCOPES.with(|slot| slot.borrow_mut().take()) else {
        return;
    };
    stmt::simple::restore_scopes(inherited.scopes);
    // The block is a scope of its own inside them: what it declares is its
    // own, and a `BEGIN` in it is a nested one (#20166).
    stmt::simple::push_scope_without_params();
    stmt::simple::restore_package_path(inherited.package_path);
    stmt::simple::set_current_language_version(&inherited.language_version);
}

thread_local! {
    /// How many fragment parses ([`parse_fragment_unfinalized`]) are in progress on
    /// this thread. A fragment is part of an enclosing unit whose prologue
    /// effects it cannot see, so none of its `BEGIN`s runs at parse time
    /// (ADR-17558 slice 5).
    static FRAGMENT_DEPTH: std::cell::Cell<u32> = const { std::cell::Cell::new(0) };
}

thread_local! {
    /// Whether the parse in progress is that of a regex's code block
    /// ([`parse_regex_code_with_user_subs`]), which does not see the package it
    /// is in.
    static REGEX_CODE: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Whether the parse in progress is a fragment's (see `FRAGMENT_DEPTH`).
// Cost: O(1).
pub(in crate::parser) fn in_fragment_parse() -> bool {
    FRAGMENT_DEPTH.with(|depth| depth.get() > 0)
}

/// Parse an internal expression *fragment* (a role type argument re-parsed at
/// run time, ...) rather than a compilation unit.
///
/// Two things separate this from [`parse_program`]. A fragment's statements are
/// not in mainline sink context, so the "Useless use of ... in sink context"
/// pass is skipped — otherwise re-parsing the `Int` of `R1[Int]` reported a
/// spurious `Useless use of constant value Int`. And because `parse_program`
/// clears the warning buffer up front, an unguarded nested parse also *dropped*
/// the enclosing unit's real warnings, so they are saved and restored here.
pub fn parse_fragment(input: &str) -> Result<(Vec<Stmt>, Option<String>), ParseFailure> {
    let (stmts, finish) = parse_fragment_unfinalized(input)?;
    Ok((crate::rakuast::frontend::finish_unit(stmts)?, finish))
}

/// [`parse_fragment`] without the finalization: the parser's own tree, which
/// only the finalization or the RakuAST view may consume (see
/// [`parse_program_unfinalized`]).
pub fn parse_fragment_unfinalized(
    input: &str,
) -> Result<(Vec<Stmt>, Option<String>), ParseFailure> {
    // See the matching call in `parse_program`.
    crate::parse_hooks::note_source(input);
    crate::parser::static_outer_latch::note_mention(input);
    crate::parser::succeed_latch::note_mention(input);
    let saved_warnings = PARSE_WARNINGS.with(|w| std::mem::take(&mut *w.borrow_mut()));
    let saved_markers = VCS_CONFLICT_MARKERS.with(|m| std::mem::take(&mut *m.borrow_mut()));
    let saved_source_state = primary::snapshot_source_state();
    let saved_scopes = stmt::simple::snapshot_scopes();
    let saved_package_path = stmt::simple::snapshot_package_path();
    let saved_unit_package = stmt::simple::snapshot_unit_package();
    let saved_language_version = stmt::simple::current_language_version();
    // `parse_program` resets the unit's slang state (hooks, parser modes,
    // declarator keywords); a regex code block parsed in the middle of a unit
    // that activated a slang must leave it active for the rest of the unit
    // (EEL's `pattern` after a `/ a { ... } /`, #16888).
    let saved_slang_hooks = stmt::simple::hooks_snapshot();
    let saved_slang_modes = stmt::simple::slang_modes_snapshot();
    let saved_declare_keywords = stmt::simple::declare_keywords_snapshot();
    // A fragment is not a compilation unit: it must not replace the
    // declarator docs the enclosing unit's parse published.
    let saved_unit_docs = decl_doc::take_unit_docs();
    // `parse_program` starts by clearing "an import could not be scanned", which
    // would make the enclosing unit's type index look exhaustive again: a
    // regex code block parsed in the middle of a module with an unresolved
    // `use` then turned every later undeclared type name into a gobbled block.
    let type_index_was_incomplete = !stmt::simple::type_index_is_complete();
    // A fragment is part of the enclosing unit: a `BEGIN` before it still
    // precedes the unit's later `use`s, and one inside it does too.
    // A block nested in the unit keeps the unit's parse-time state live: its
    // `BEGIN`s are the unit's (#20166).
    let block = inherits_enclosing_unit();
    let saved_unit = (!block).then(|| {
        (
            stmt::simple::take_unit_effects_seen(),
            stmt::simple::take_parse_time_uses(),
        )
    });
    // Its statements are not the unit's: what they would note as the unit's
    // declarations is dropped afterwards, but what its `BEGIN`s left in the
    // unit's variables is kept.
    let block_saved = block.then(|| {
        let state = stmt::simple::take_parse_time_uses();
        stmt::simple::restore_parse_time_uses(state.clone());
        state
    });
    let was_block = IN_BLOCK_FRAGMENT.with(|flag| flag.replace(block));
    SUPPRESS_SINK_WARNINGS.with(|f| f.set(true));
    FRAGMENT_DEPTH.with(|depth| depth.set(depth.get() + 1));
    let result = parse_program_unfinalized(input);
    FRAGMENT_DEPTH.with(|depth| depth.set(depth.get() - 1));
    SUPPRESS_SINK_WARNINGS.with(|f| f.set(false));
    IN_BLOCK_FRAGMENT.with(|flag| flag.set(was_block));
    if let Some(saved) = block_saved {
        stmt::simple::restore_unit_state_keeping_begin_values(saved);
    }
    if let Some((effects_were_seen, parse_time_uses)) = saved_unit {
        stmt::simple::restore_parse_time_uses(parse_time_uses);
        let (begin_now, prologue_now) = stmt::simple::take_unit_effects_seen();
        stmt::simple::restore_unit_effects_seen((
            effects_were_seen.0 || begin_now,
            effects_were_seen.1 || prologue_now,
        ));
    }
    if type_index_was_incomplete {
        stmt::simple::note_type_index_incomplete();
    }
    decl_doc::set_unit_docs(saved_unit_docs);
    PARSE_WARNINGS.with(|w| *w.borrow_mut() = saved_warnings);
    VCS_CONFLICT_MARKERS.with(|m| *m.borrow_mut() = saved_markers);
    primary::restore_source_state(saved_source_state);
    stmt::simple::restore_scopes(saved_scopes);
    stmt::simple::restore_package_path(saved_package_path);
    stmt::simple::restore_unit_package(saved_unit_package);
    stmt::simple::set_current_language_version(&saved_language_version);
    stmt::simple::restore_hooks(saved_slang_hooks);
    stmt::simple::restore_slang_modes(saved_slang_modes);
    stmt::simple::restore_declare_keywords(saved_declare_keywords);
    result
}

/// Add a warning message during parsing, tagged with `line` (1-based, the
/// caller's own position — see [`primary::current_line_number`]). Collected
/// and emitted after parse completes. Also tags the message with the file
/// currently being parsed (`parser_source_file()`), which is swapped per
/// compilation unit (unlike `parser_program_path()`, which stays pinned to
/// the top-level script) — so a warning raised while parsing a `use`d
/// module's own source correctly names that module's file, not the
/// importer's — see `PARSE_WARNINGS`. Both are baked directly into the
/// stored message text (an `"\n    at FILE:LINE"` suffix, mirroring
/// Rakudo's own compile-warning location line) rather than kept as separate
/// tuple fields, so the location survives the precompilation-cache
/// round-trip for free (`ParseEffects::warnings` only persists the message
/// text — see `take_parse_warnings`'s callers). `write_warn_to_stderr`
/// recognizes this suffix and skips appending its own (wrong, current-
/// execution-position) backtrace.
pub(super) fn add_parse_warning(msg: String, line: i64) {
    let file = stmt::simple::parser_source_file();
    let display_file = file.as_deref().unwrap_or("-e");
    let tagged = format!("{msg}\n    at {display_file}:{line}");
    PARSE_WARNINGS.with(|w| w.borrow_mut().push((file, tagged)));
}

/// [`add_parse_warning`] for one of rakudo's "Potential difficulties": the
/// worry is listed under that header, with its location and, when known, the
/// `------>` line pointing at the construct (`pointer`).
// Cost: O(m), m = the message's length.
pub(super) fn add_parse_worry(msg: String, line: i64, pointer: Option<String>) {
    let file = stmt::simple::parser_source_file();
    let tagged = format!("{WORRY_HEADER}\n{}", worry_text(&msg, line, pointer));
    PARSE_WARNINGS.with(|w| w.borrow_mut().push((file, tagged)));
}

/// One worry as its "Potential difficulties" report lists it.
// Cost: O(m), m = the message's length.
fn worry_text(msg: &str, line: i64, pointer: Option<String>) -> String {
    let file = stmt::simple::parser_source_file();
    let display_file = file.as_deref().unwrap_or("-e");
    let mut text = format!("    {msg}\n    at {display_file}:{line}");
    if let Some(pointer) = pointer {
        text.push_str("\n    ------> ");
        text.push_str(&pointer);
    }
    text
}

/// The header rakudo lists a unit's compile-time worries under.
pub const WORRY_HEADER: &str = "Potential difficulties:";

/// The parse warnings `f` adds, taken back out of the unit's list so the
/// caller can publish them later (`unit_passes`).
// Cost: O(w) plus `f`, w = warnings `f` adds.
pub(crate) fn capture_parse_warnings(f: impl FnOnce()) -> Vec<(Option<String>, String)> {
    let before = PARSE_WARNINGS.with(|w| w.borrow().len());
    f();
    PARSE_WARNINGS.with(|w| w.borrow_mut().split_off(before))
}

/// Record a detected VCS conflict marker (`<<<<<<<` ... `>>>>>>>` block) at the
/// given 1-based line. Collected during parsing and, if any were found, turned
/// into an `X::Comp::Group` (or a lone `X::Comp::AdHoc`) after the parse — this
/// mirrors rakudo's "Found a version control conflict marker" compile error.
pub(super) fn record_vcs_conflict_marker(line: i64) {
    VCS_CONFLICT_MARKERS.with(|m| m.borrow_mut().push(line));
}

/// Take and clear the collected VCS conflict markers, deduplicating by line
/// (parser backtracking may re-visit the same marker more than once).
fn take_vcs_conflict_markers() -> Vec<i64> {
    let all: Vec<i64> = VCS_CONFLICT_MARKERS.with(|m| m.borrow_mut().drain(..).collect());
    let mut seen = std::collections::HashSet::new();
    let mut lines = Vec::new();
    for line in all {
        if seen.insert(line) {
            lines.push(line);
        }
    }
    lines
}

/// Build the compile-time error rakudo raises for VCS conflict markers. A single
/// marker becomes a bare `X::Comp::AdHoc`; two or more become an
/// `X::Comp::Group` whose `sorrows` hold all but the last marker and whose
/// `panic` is the last one. Each carries `payload`/`message`/`line`.
fn build_vcs_conflict_error(lines: &[i64]) -> ParseFailure {
    const PAYLOAD: &str = "Found a version control conflict marker";
    let make_adhoc = |line: i64| -> crate::ast::compile_error::CompileError {
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "payload",
            crate::ast::compile_error::ErrAttr::str(PAYLOAD.to_string()),
        );
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(PAYLOAD.to_string()),
        );
        attrs.insert("line", crate::ast::compile_error::ErrAttr::int(line));
        crate::ast::compile_error::CompileError::make_instance(
            crate::symbol::Symbol::intern("X::Comp::AdHoc"),
            attrs,
        )
    };

    let mut err = ParseFailure::new(PAYLOAD);
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    if lines.len() <= 1 {
        let line = lines.first().copied().unwrap_or(1);
        err.set_line(Some(line as usize));
        err.exception = Some(Box::new(make_adhoc(line)));
        return err;
    }

    let (panic_line, sorrow_lines) = lines.split_last().unwrap();
    let sorrows: Vec<crate::ast::compile_error::ErrAttr> =
        sorrow_lines.iter().map(|&l| make_adhoc(l).into()).collect();
    let panic = make_adhoc(*panic_line);
    let mut group_attrs = crate::ast::compile_error::ErrAttrs::new();
    group_attrs.insert(
        "sorrows",
        crate::ast::compile_error::ErrAttr::array(sorrows),
    );
    group_attrs.insert("worries", crate::ast::compile_error::ErrAttr::array(vec![]));
    group_attrs.insert("panic", panic.into());
    group_attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(PAYLOAD.to_string()),
    );
    err.set_line(Some(*panic_line as usize));
    err.exception = Some(Box::new(
        crate::ast::compile_error::CompileError::make_instance(
            crate::symbol::Symbol::intern("X::Comp::Group"),
            group_attrs,
        ),
    ));
    err
}

/// Build the compile-time error a `use`d module's `EXPORTHOW` raises:
/// `X::EXPORTHOW::Conflict` or `X::EXPORTHOW::NothingToSupersede`.
fn build_exporthow_error(error: stmt::simple::ExportHowError) -> ParseFailure {
    use stmt::simple::ExportHowError;
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    let (class, message) = match &error {
        ExportHowError::Conflict {
            directive,
            declarator,
        } => {
            attrs.insert(
                "directive",
                crate::ast::compile_error::ErrAttr::str(directive.to_string()),
            );
            attrs.insert(
                "declarator",
                crate::ast::compile_error::ErrAttr::str(declarator.clone()),
            );
            (
                "X::EXPORTHOW::Conflict",
                format!(
                    "'EXPORTHOW::{directive}::{declarator}' conflicts with an existing meta-object imported into this lexical scope"
                ),
            )
        }
        ExportHowError::NothingToSupersede { declarator } => {
            attrs.insert(
                "declarator",
                crate::ast::compile_error::ErrAttr::str(declarator.clone()),
            );
            (
                "X::EXPORTHOW::NothingToSupersede",
                format!("There is no package declarator '{declarator}' to supersede"),
            )
        }
    };
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    let mut err = ParseFailure::new(message);
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    err.exception = Some(Box::new(
        crate::ast::compile_error::CompileError::make_instance(
            crate::symbol::Symbol::intern(class),
            attrs,
        ),
    ));
    err
}

/// Build the compile-time error rakudo raises when a `whenever` block appears
/// outside the lexical scope of a `supply`/`react` block: `X::Comp::WheneverOutOfScope`.
fn build_whenever_out_of_scope_error(line: i64) -> ParseFailure {
    const MESSAGE: &str =
        "Cannot have a 'whenever' block outside the scope of a 'supply' or 'react' block";
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(MESSAGE.to_string()),
    );
    attrs.insert(
        "payload",
        crate::ast::compile_error::ErrAttr::str(MESSAGE.to_string()),
    );
    if line > 0 {
        attrs.insert("line", crate::ast::compile_error::ErrAttr::int(line));
    }
    let mut err = ParseFailure::new(MESSAGE);
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    if line > 0 {
        err.set_line(Some(line as usize));
    }
    err.exception = Some(Box::new(
        crate::ast::compile_error::CompileError::make_instance(
            crate::symbol::Symbol::intern("X::Comp::WheneverOutOfScope"),
            attrs,
        ),
    ));
    err
}

/// Take and clear all parse warnings collected during the last parse, paired
/// with the source file each was raised against (see `PARSE_WARNINGS`).
/// Deduplicates warnings that may have been generated by parser backtracking.
// Cost: O(w log w), w = the warnings, plus the hash of each text.
pub fn take_parse_warnings() -> Vec<(Option<String>, String)> {
    let all: Vec<(Option<String>, String)> =
        PARSE_WARNINGS.with(|w| w.borrow_mut().drain(..).collect());
    let mut seen = std::collections::HashSet::new();
    let mut warnings = Vec::new();
    for w in all {
        if seen.insert(w.clone()) {
            warnings.push(w);
        }
    }
    // rakudo lists the worries of its CHECK phase ahead of the grammar's.
    warnings.sort_by_key(|(_, text)| is_grammar_worry(text));
    warnings
}

/// Put back what [`take_parse_warnings`] took, for the caller that reports it.
// Cost: O(w), w = the warnings.
pub fn put_back_parse_warnings(warnings: Vec<(Option<String>, String)>) {
    PARSE_WARNINGS.with(|w| {
        w.borrow_mut().splice(0..0, warnings);
    });
}

/// Whether the worry `listed` is one rakudo's grammar notices as it reads the
/// construct, not one of the CHECK phase, which a unit that does not parse
/// never reaches.
// Cost: O(1).
pub fn is_grammar_worry(listed: &str) -> bool {
    let text = listed.strip_prefix(WORRY_HEADER).unwrap_or(listed);
    [
        "Leading 0 has no meaning",
        "Space is not significant here",
        "Redeclaration of symbol",
        "Apparent sequence operator",
        "Comma found before apparent",
    ]
    .iter()
    .any(|start| text.trim_start().starts_with(start))
}

static PARSE_MEMO_ENABLED: OnceLock<bool> = OnceLock::new();

pub(super) fn parse_memo_enabled() -> bool {
    *PARSE_MEMO_ENABLED.get_or_init(|| {
        #[cfg(not(target_arch = "wasm32"))]
        {
            std::env::var("MUTSU_PARSE_MEMO")
                .map(|v| v != "0")
                .unwrap_or(true)
        }
        #[cfg(target_arch = "wasm32")]
        {
            true
        }
    })
}

/// Invalidate all parse memo caches.  Called when a new user-declared operator
/// changes parsing behavior (e.g. circumfix, postcircumfix, prefix operators).
pub fn invalidate_all_memos() {
    invalidate_term_memos();
    if parse_memo_enabled() {
        stmt::reset_statement_memo();
    }
}

/// Invalidate the expression and primary memos, keeping the statement memo:
/// for a syntax change that ends with its block. A lookahead past the block may
/// have read an expression under the ended syntax, but every statement parsed
/// under it lies inside the block, next to the `use` that brings it. A second
/// parse of the block (a bare block is first tried as a hash composer) must
/// replay those statements: parsing them again would run their `BEGIN`s and
/// declarations twice.
// Cost: O(m), m = memoized expressions and terms.
pub(in crate::parser) fn invalidate_term_memos() {
    if parse_memo_enabled() {
        expr::reset_expression_memo();
        primary::reset_primary_memo();
    }
}

pub use primary::{
    QuoteWordsPart, angle_word_is_numeric_literal, angle_word_literal, angle_words_expr,
    context_statements, context_statements_expr, normalized_quote, quotewords_spelled_parts,
    word_quote_items,
};

fn line_col_at_offset(source: &str, offset: usize) -> (usize, usize) {
    let offset = offset.min(source.len());
    let prefix = &source[..offset];
    let line = prefix.matches('\n').count() + 1;
    let col = prefix
        .rsplit('\n')
        .next()
        .map(|segment| segment.chars().count() + 1)
        .unwrap_or(1);
    (line, col)
}

fn leading_ws_bytes(input: &str) -> usize {
    input.len().saturating_sub(input.trim_start().len())
}

fn near_snippet(input: &str, max_chars: usize) -> Option<String> {
    let trimmed = input.trim_start();
    if trimmed.is_empty() {
        None
    } else {
        Some(trimmed.chars().take(max_chars).collect())
    }
}

/// Whether one parser failure message is an operand parser's "expected
/// expression after ... operator" (or "right-hand expression") diagnosis.
/// The message may be a merged `expected A or B or ...` list, so each
/// `expression after X` alternative is cut at the next ` or `.
// Cost: O(m), m = message length.
fn names_missing_operand_after_operator(message: &str) -> bool {
    if message.contains("expected right-hand expression")
        || message.contains("exponent expression after '**'")
        || message.contains("range RHS after")
    {
        return true;
    }
    message.match_indices("expression after ").any(|(at, key)| {
        let alternative = &message[at + key.len()..];
        let alternative = alternative.split(" or ").next().unwrap_or(alternative);
        alternative.trim_end().ends_with(" operator")
    })
}

/// The length of the assignment metaoperator (`+=`, `//=`, `.=`) `text` starts
/// with, when there is nothing to assign before the statement or its bracket ends.
// Cost: O(k), k = length of the operator and the whitespace after it.
fn dangling_assignment(text: &str) -> Option<usize> {
    let eq = text.find('=')?;
    let (op, after) = (&text[..eq], &text[eq + 1..]);
    let is_op = matches!(
        op,
        "+" | "-"
            | "*"
            | "/"
            | "%"
            | "**"
            | "~"
            | "x"
            | "xx"
            | "."
            | ","
            | "||"
            | "&&"
            | "^^"
            | "//"
            | "+&"
            | "+|"
            | "+^"
            | "+<"
            | "+>"
            | "~&"
            | "~|"
            | "~^"
            | "min"
            | "max"
            | "div"
            | "mod"
            | "gcd"
            | "lcm"
    );
    let after = after.trim_start();
    (is_op && (after.is_empty() || after.starts_with([';', ')', ']', '}']))).then_some(eq + 1)
}

/// Whether `before` (the source up to the parse failure) ends in an infix
/// operator that has no operand after it. Word operators must stand alone
/// (`1 and`, not `1 band`), and a plain `=` after a declarator is rakudo's
/// "Malformed initializer", not a missing term.
// Cost: O(k) for the operator table plus the declarator probe, k = length of
// the current statement.
fn source_ends_with_infix(before: &str) -> bool {
    const SYMBOLS: &[&str] = &[
        "&&", "||", "^^", "//", ":=", "=>", "⇒", "!!", ".=", "..", "...^", "^...", "...", "R-",
        "R+", "R*", "=", "==", "!=", "<=", ">=", "<", ">", "~~", "!~~", "===", "!==", "=:=", "<=>",
    ];
    const COMPARISONS: &[&str] = &[
        "==", "!=", "<=", ">=", "<", ">", "~~", "!~~", "===", "!==", "=:=", "<=>",
    ];
    const WORDS: &[&str] = &[
        "and",
        "or",
        "xor",
        "andthen",
        "orelse",
        "notandthen",
        "Z",
        "X",
        "but",
        "does",
        "ff",
        "fff",
        "eq",
        "ne",
        "lt",
        "gt",
        "le",
        "ge",
        "leg",
        "cmp",
        "eqv",
        "before",
        "after",
    ];
    let before = before.trim_end();
    let word_start_ok = |at: usize| {
        !before[..at].chars().next_back().is_some_and(|c| {
            c.is_alphanumeric() || c == '_' || c == '-' || c == '$' || c == '@' || c == '%'
        })
    };
    for op in WORDS {
        if before.ends_with(op) && word_start_ok(before.len() - op.len()) {
            return true;
        }
    }
    for op in SYMBOLS {
        let Some(head) = before.strip_suffix(op) else {
            continue;
        };
        // `==`, `<=`, `!=` and friends are other operators ending in `=`; `+=`
        // and friends assign.
        if *op == "=" && head.ends_with(['+', '-', '*', '/', '%', '&', '|', '^', '~']) {
            return true;
        }
        // A space in front of `==` and friends tells them from the end of a
        // term (`%h<a>`, `$x=`).
        if COMPARISONS.contains(op) {
            if head.ends_with(char::is_whitespace) {
                return true;
            }
            continue;
        }
        if *op == "=" && head.ends_with(['=', '<', '>', '!', '?', ':', '.', 'x']) {
            continue;
        }
        if *op == "=" {
            let statement = head.rsplit([';', '{', '}']).next().unwrap_or(head);
            let declares = statement
                .split_whitespace()
                .next()
                .is_some_and(|w| matches!(w, "my" | "our" | "state" | "has" | "let" | "temp"));
            if declares {
                continue;
            }
        }
        return true;
    }
    false
}

/// Whether `before` ends in a number, a variable or a closing bracket.
// Cost: O(w), w = length of the last word and the whitespace after it.
fn source_ends_with_term(before: &str) -> bool {
    let before = before.trim_end();
    let word = before
        .rfind(|c: char| !c.is_alphanumeric() && !matches!(c, '_' | '-' | '\'' | '.'))
        .map_or(before, |at| &before[at..]);
    // `$^a`, `$!x`, `$*OUT`
    let twigil = word.len() > 1
        && word.starts_with(['^', ':', '!', '*', '?', '='])
        && before[..before.len() - word.len()].ends_with(['$', '@', '%', '&']);
    // A sigil with nothing behind it is an anonymous variable; `%` may be the
    // operator.
    before.ends_with([')', ']', '}', '"', '\'', '$', '@'])
        || twigil
        || before.ends_with("$!")
        || before.ends_with("$/")
        || dangling_prefix::ends_with_word_subscript(before)
        || word.starts_with(['$', '@', '%', '&']) && word.len() > 1
        || word
            .trim_start_matches(|c: char| !c.is_alphanumeric())
            .starts_with(|c: char| c.is_ascii_digit())
}

fn parse_error_hint(message: &str) -> Option<&'static str> {
    if message.contains("method name") {
        Some("check method-call syntax after '.' (for example: '$obj.method').")
    } else if message.contains("identifier after '::'") {
        Some("qualified names require an identifier after each '::'.")
    } else if message.contains("after ','") {
        Some("a comma usually requires another expression or argument after it.")
    } else if message.contains("after comparison operator")
        || message.contains("after additive operator")
        || message.contains("after multiplicative operator")
    {
        Some("binary operators require a right-hand expression.")
    } else {
        None
    }
}

fn with_parse_hint(mut err: ParseFailure) -> ParseFailure {
    if let Some(hint) = parse_error_hint(&err.message) {
        err.set_hint(Some(hint.to_string()));
    }
    err
}

/// The message of a second term with no operator between.
pub(in crate::parser) const TWO_TERMS: &str = "Confused. Two terms in a row";

/// What rakudo says of a non-ASCII symbol or number that follows a term at
/// byte `at` of `source`, where a word or an ASCII term is "Two terms in a
/// row": directly after the term it reads as a postfix no one declared
/// (`1Ⅳ`, `$x∞`), after a space as nothing at all (#23084).
// Cost: O(1).
fn symbol_after_term(source: &str, at: usize) -> Option<&'static str> {
    let next = source.get(at..)?.chars().next()?;
    // An underscore no number takes (`1.0__1`, `1_.5`).
    if next == '_' && source[..at].ends_with(|c: char| c.is_ascii_digit()) {
        return Some("Confused");
    }
    if next.is_ascii() || (next.is_alphabetic() && !next.is_numeric()) {
        return None;
    }
    let spaced = source[..at].ends_with(char::is_whitespace);
    Some(if spaced { "Confused" } else { "Bogus postfix" })
}

/// Where rakudo reports the block that is missing at byte `at` of `source`: the
/// place it shows and the place whose line it names. It shows the end of the
/// header and names the line the parser got to. At the end of a block or of the
/// source both are that point.
// Cost: O(s), s = the white space and comments around `at`.
fn place_of_missing_block(error: &PError, source: &str, at: usize) -> Option<(usize, usize)> {
    let message = error.messages.first()?;
    let block = message.ends_with("Missing block")
        || message.contains("Unable to parse ") && message.ends_with(" definition")
        || message.ends_with("Malformed parameter")
            && !source[at..].starts_with(',')
            && !misses_default(&source[at..]);
    // A modifier where the block belongs is what is wrong: `if True \u{23cf}if { }`.
    if !block || stmt::is_stmt_modifier_keyword(&source[at..]) {
        return None;
    }
    let header = source[..at].trim_end().len();
    let next = helpers::ws(&source[header..]).map_or(at, |(rest, _)| source.len() - rest.len());
    // `sub f($x { }`: the block is there, inside the open signature.
    let head = &source[..header];
    let in_signature = head.rfind('(') > head.rfind(')');
    let ends = source[next..].is_empty()
        || source[next..].starts_with('}')
        || in_signature && source[next..].starts_with('{');
    Some((if ends { next } else { header }, next))
}

/// Where rakudo reports the failure at byte `at` of `source`: what is missing
/// after a term belongs right after the term, before the space that follows it
/// (`say 1\u{23cf} 2`, `if 1\u{23cf} say 2`).
// Cost: O(s), s = the white space.
fn place_after_term(error: &PError, source: &str, at: usize) -> usize {
    let belongs_to_term = error.messages.first().is_some_and(|message| {
        [
            "Two terms in a row",
            "Malformed initializer",
            "Malformed my",
            "Malformed our",
            "Malformed state",
            "Malformed has",
        ]
        .iter()
        .any(|end| message.ends_with(end))
            || message.contains("Unable to parse expression in argument list;")
    });
    // A modifier where the block belongs is what is wrong: `if True \u{23cf}if { }`.
    if !belongs_to_term || stmt::is_stmt_modifier_keyword(&source[at..]) {
        return at;
    }
    source[..at].trim_end_matches([' ', '\t']).len()
}

/// Whether `tail` starts with the `=` of a parameter that has no default
/// (`sub f($a = ) { }`), where rakudo stops.
// Cost: O(w), w = white space behind the `=`.
fn misses_default(tail: &str) -> bool {
    tail.strip_prefix('=')
        .is_some_and(|after| after.trim_start().starts_with([')', ';', ']']))
}

/// Where rakudo shows the typed failure `message` found at byte `at` of
/// `source`: a conditional without its `!!` at the `??`.
// Cost: O(n), n = the length of the conditional, for that failure.
fn place_of_typed(message: &str, source: &str, at: usize) -> usize {
    let (before, tail) = source.split_at(at);
    if message.contains("?? but no !!")
        || message.contains("to use inside ?? !!")
        || message.contains("Please use !! rather than")
    {
        return question_before(before).unwrap_or(at);
    }
    if message.ends_with("Malformed parameter") && !tail.starts_with(',') && !misses_default(tail) {
        return before.trim_end().len();
    }
    at
}

/// The `??` at the end of `before` that has no `!!` behind it.
// Cost: O(n), n = length of the text from the `??` on.
fn question_before(before: &str) -> Option<usize> {
    let mut end = before.len();
    let mut answered = 0usize;
    loop {
        let here = &before[..end];
        let question = here.rfind("??").max(here.rfind('\u{2047}'));
        let bang = here.rfind("!!").max(here.rfind('\u{203c}'));
        let question = question?;
        if bang.is_some_and(|bang| bang > question) {
            answered += 1;
            end = bang?;
        } else if answered > 0 {
            answered -= 1;
            end = question;
        } else {
            return Some(question);
        }
    }
}

/// Render one parser failure into the `ParseFailure` every consumer sees: its
/// position in `source`, the `X::`-typed message where one of the failed
/// alternatives diagnosed the input precisely, rakudo's `.pre`/`.post` context,
/// and a hint where the message shape admits one.
///
/// Extracted from [`parse_program`] so error *recovery* can render the failures
/// it skips over to exactly the same standard (ADR-0065 S3). A `PError`'s
/// `remaining_len` is the length of the unconsumed tail, which is a property of
/// the shared buffer rather than of whichever suffix the failing parser was
/// invoked on — so this renders a failure from a nested `statement(rest)` call
/// against the whole `source` correctly, with no offset arithmetic at the call
/// site.
///
/// The caller decides what a *fatal* diagnosis means; this only builds the
/// error.
fn render_parse_error(source: &str, e: PError) -> ParseFailure {
    // `my $x = + ;`, whose initializer committed to a term.
    if e.messages
        .first()
        .is_some_and(|message| message.ends_with("Malformed initializer"))
        && let Some(at) = e.consumed_from(source.len())
        && let Some(dangling) = dangling_prefix::error_at(source, source.floor_char_boundary(at))
    {
        return render_parse_error(source, dangling);
    }
    if e.is_fatal() {
        // Fatal parse errors (e.g. bare say/print/put) pass through directly
        let mut message = format!("{}", e);
        if message == TWO_TERMS
            && let Some(at) = e.consumed_from(source.len())
            && let Some(reason) = symbol_after_term(source, at)
        {
            message = format!("Confused. {reason}");
        }
        let second_term = e
            .consumed_from(source.len())
            .and_then(|at| second_term::report(&e, source, source.floor_char_boundary(at)));
        if let Some(second) = &second_term
            && message.starts_with("Confused. Two terms") | !message.starts_with("Confused.")
        {
            message.clone_from(&second.message);
        }
        let mut err = ParseFailure::new(message);
        err.set_code(Some(RuntimeErrorCode::ParseGeneric));
        // A fatal raised with `fatal_at` carries the failure position;
        // surface it as line/column so the CLI/`is_run` render the
        // ===SORRY!=== snippet with the offending line.
        let mut shown_elsewhere = false;
        if let Some(consumed) = e.consumed_from(source.len()) {
            // A failure in text the parser copied (an unescaped quote body)
            // counts from the end of the copy.
            let consumed = source.floor_char_boundary(consumed);
            // The place that is shown, and the one whose line is reported: the
            // end of the first term and the second one, or of a header and
            // where its block belongs.
            let (near_offset, reported) = match &second_term {
                Some(second) => (second.excerpt, second.reported),
                None => place_of_missing_block(&e, source, consumed).unwrap_or_else(|| {
                    let place = place_after_term(&e, source, consumed);
                    let place = place_of_typed(&err.message, source, place);
                    (place, place)
                }),
            };
            let (mut line_num, col_num) = line_col_at_offset(source, near_offset);
            shown_elsewhere = reported != near_offset;
            if second_term.is_some() || shown_elsewhere {
                err.set_echo_position(line_num, col_num);
                line_num = line_col_at_offset(source, reported).0;
            }
            err.set_line(Some(line_num));
            err.set_column(Some(col_num));
            let pos = source[..near_offset].chars().count();
            err.set_parse_pos(pos);
            if e.exception.is_none() {
                let (pre, post) = crate::source_excerpt::prepost_of_pos(source, pos);
                err.set_pre_post_context(pre, post);
            }
        }
        if let Some(ex) = e.exception {
            let mut ex = ex;
            // A fatal diagnosis's own exception (built far from here,
            // e.g. `pod_begin_without_identifier_error`) usually carries
            // only `message`. `err.set_line` above computed the real
            // `line`/`column` from the failure position; without also
            // copying them onto the exception's own attributes here,
            // `$!.line`/`$!.column` (the actual X::Comp accessors, read
            // straight from the instance) stayed unset even though the
            // CLI's own `===SORRY!===` rendering (which reads `err`
            // directly) already had them. Other X::Comp builders in this
            // file (`build_vcs_conflict_error`, etc.) set `line` on their
            // exception's attrs by hand at construction; this generalizes
            // that for every site that instead relies on `remaining_len`.
            let attrs = &mut ex.attrs;
            if let Some(line) = err.line() {
                attrs
                    .insert_if_absent("line", crate::ast::compile_error::ErrAttr::int(line as i64));
            }
            if let Some(column) = err.column() {
                attrs.insert_if_absent(
                    "column",
                    crate::ast::compile_error::ErrAttr::int(column as i64),
                );
            }
            if let Some(pos) = err.parse_pos() {
                attrs.insert_if_absent("pos", crate::ast::compile_error::ErrAttr::int(pos as i64));
                // The excerpt is otherwise derived from the line.
                if shown_elsewhere {
                    let (pre, post) = crate::source_excerpt::prepost_of_pos(source, pos);
                    attrs.insert_if_absent("pre", crate::ast::compile_error::ErrAttr::str(pre));
                    attrs.insert_if_absent("post", crate::ast::compile_error::ErrAttr::str(post));
                }
            }
            err.exception = Some(ex);
        }
        return err;
    }
    if let Some(consumed) = e.consumed_from(source.len()) {
        let consumed = source.floor_char_boundary(consumed);
        let tail = &source[consumed..];
        // A symbol no one declared, directly after a term, is read as a postfix
        // (`$x⟨3⟩`).
        if e.typed_convention_message().is_none()
            && source_ends_with_term(&source[..consumed])
            && symbol_after_term(source, consumed) == Some("Bogus postfix")
        {
            return render_parse_error(source, PError::fatal_at(TWO_TERMS.to_string(), tail));
        }
        if e.typed_convention_message().is_none()
            && let Some(dangling) = dangling_prefix::error_at(source, consumed)
        {
            return render_parse_error(source, dangling);
        }
        // An infix where a term belongs is reported right after it.
        let after_infix = e
            .typed_convention_message()
            .is_some_and(|message| message.starts_with("X::Syntax::InfixInTermPosition"));
        // `-..5`: the prefix misses its operand first.
        if after_infix && let Some(dangling) = dangling_prefix::before_infix(source, consumed) {
            return render_parse_error(source, dangling);
        }
        let blanks = if after_infix {
            0
        } else {
            leading_ws_bytes(tail)
        };
        let near_offset = consumed + blanks;
        let (line_num, col_num) = line_col_at_offset(source, near_offset);
        // One of the alternatives that failed here may have diagnosed the
        // input precisely and named its Raku exception class in the
        // `"X::Type: text"` convention (`X::Syntax::CannotMeta: Cannot do
        // . because it is too fiddly`). Every message merged into a
        // `PError` shares the same furthest failure position
        // (`BestError` only merges at an equal score), so such a
        // message describes *this* failure and is strictly better than
        // the generic "Confused." wrapper — which would otherwise bury it
        // inside an "expected A or B or …" list and leave the exception
        // classed `X::Syntax::Confused`.
        // An infix operator with no term after it (`42 *`, `1 +;`, `(1 +)`)
        // is rakudo's `X::Comp::AdHoc: Missing required term after infix`. The
        // operand parsers each fail with their own "expected expression after
        // ... operator" text; at the furthest failure position, with nothing
        // but a statement or bracket end after it, that is this diagnosis.
        // Operators whose operand parser fails without an "after X operator"
        // alternative (`1 and`, `1 =>`, `1 Z`) are recognised by the source
        // text in front of the failure instead.
        // With a term in front of the failure, the operator has its operand, in a
        // bracket that is left open: `1 + (2 * 3`.
        let operand_left_open = source_ends_with_term(&source[..consumed])
            .then(|| unclosed::error_at(tail))
            .flatten();
        let missing_term_after_infix = e.typed_convention_message().is_none()
            && operand_left_open.is_none()
            && tail.trim_start().starts_with([';', ')', ']', '}']) | tail.trim().is_empty()
            && (e
                .messages
                .iter()
                .any(|m| names_missing_operand_after_operator(m))
                || source_ends_with_infix(&source[..consumed]));
        // The operator of `$x += ;` was not consumed: the error is after it.
        let operator = (e.typed_convention_message().is_none()
            && source_ends_with_term(&source[..consumed]))
        .then(|| dangling_assignment(tail))
        .flatten();
        let missing_term_after_infix = missing_term_after_infix || operator.is_some();
        let operator = operator.unwrap_or(0);
        let (consumed, col_num) = (consumed + operator, col_num + operator);
        // `(1..)`, `(..)`: a range without an end.
        let open_range = (missing_term_after_infix || after_infix)
            && tail.starts_with([')', ']'])
            && source[..consumed]
                .strip_suffix("..")
                .is_some_and(|head| !head.ends_with('.'));
        let missing_term_message = if open_range {
            "X::Comp::AdHoc: Please use ..* for indefinite range"
        } else {
            "X::Comp::AdHoc: Missing required term after infix"
        };
        let typed_message = if missing_term_after_infix || open_range {
            Some(missing_term_message)
        } else {
            e.typed_convention_message()
        };
        if let Some(typed) = typed_message {
            let shown =
                if missing_term_after_infix && source[consumed..].trim_start().starts_with(';') {
                    source[..consumed].trim_end().len()
                } else {
                    place_of_typed(typed, source, consumed)
                };
            let echo = (shown != consumed).then(|| line_col_at_offset(source, shown));
            let consumed = shown;
            let col_num = echo.map_or(col_num, |(_, column)| column);
            let mut err = ParseFailure::with_location(
                typed.to_string(),
                RuntimeErrorCode::ParseExpected,
                line_num,
                col_num,
            );
            if let Some((line, column)) = echo {
                err.set_echo_position(line, column);
            }
            // A SOFT diagnosis may still carry a structured exception —
            // the message convention preserves only the class, and some
            // sites also need the attributes rakudo's exception has
            // (`X::UnitScope::Invalid.what`). The fatal branch above
            // already forwards it; without the same here, a
            // `throws-like …, X::…, what => …` matched the class and
            // then died on `No such method 'what'`.
            // (That of `(..)` is about an infix without its left side, which is
            // not what is reported.)
            if let Some(ex) = e.exception.filter(|_| !open_range) {
                err.exception = Some(ex);
            }
            // rakudo's X::Comp family also carries `.pre`/`.post` (the
            // source text immediately around the eject point, current
            // line only). This is the one place both the full original
            // source and the failure offset are unambiguously known, so
            // compute it here rather than at each individual raise site.
            let pos = source[..consumed].chars().count();
            let (pre, post) = crate::source_excerpt::prepost_of_pos(source, pos);
            err.set_pre_post_context(pre, post);
            err.set_parse_pos(pos);
            with_parse_hint(err)
        } else if let Some(open) = unclosed::error_at(tail) {
            render_parse_error(source, open)
        } else if let Some(context) = near_snippet(tail, 60) {
            let mut err = ParseFailure::with_location(
                format!(
                    "Confused. parse error at line {}, column {}: {} — near: {:?}",
                    line_num, col_num, e, context
                ),
                RuntimeErrorCode::ParseExpected,
                line_num,
                col_num,
            );
            err.set_parse_pos(source[..near_offset].chars().count());
            with_parse_hint(err)
        } else {
            let mut err = ParseFailure::with_location(
                format!(
                    "Confused. parse error at line {}, column {}: {}",
                    line_num, col_num, e
                ),
                RuntimeErrorCode::ParseExpected,
                line_num,
                col_num,
            );
            err.set_parse_pos(source[..near_offset].chars().count());
            with_parse_hint(err)
        }
    } else {
        let mut err = ParseFailure::new(format!("Confused. parse error: {}", e));
        err.set_code(Some(RuntimeErrorCode::ParseGeneric));
        with_parse_hint(err)
    }
}

/// The failure `error` of parsing `part`, a piece of code with an end of its own
/// (the body of an interpolated closure), as a refusal with the message the
/// unit's own error would have.
// Cost: O(n), n = length of `part`.
fn refused_part(part: &str, error: PError) -> PError {
    let remaining_len = error.remaining_len;
    let mut refused = PError::from_runtime(render_parse_error(part, error));
    refused.remaining_len = remaining_len;
    refused
}

/// Parse a full program using the nom-based parser.
/// Returns `(statements, Option<finish_content>)`.
pub fn parse_program(input: &str) -> Result<(Vec<Stmt>, Option<String>), ParseFailure> {
    let (stmts, finish) = parse_program_unfinalized(input)?;
    Ok((crate::rakuast::frontend::finish_unit(stmts)?, finish))
}

/// [`parse_program`] without the finalization: the parser's own tree, typed
/// nodes and all, which only the finalization or the RakuAST view may consume.
/// Inside a `.AST` parse (`term_origins::Wanted`) the terms that remember how
/// they were spelled (`<a b  c>`) come back wrapped in `Expr::Spelled`
/// (ADR-12199); an executing parse builds none (ADR-15760 §2.4).
pub fn parse_program_unfinalized(input: &str) -> Result<(Vec<Stmt>, Option<String>), ParseFailure> {
    let _origins = term_origins::begin(true);
    let _private_calls = private_calls::begin();
    unit_prefix::take();
    // Re-entrant (a nested EVAL or module load parses from inside a running
    // program), which the claim-at-exit rule handles without a depth counter.
    let _region = crate::parse_hooks::enter_parse_region();
    // A unit that mentions a deferral builtin needs method dispatch frames
    // from here on — decided on the source text, before any of its routines
    // can be called (a method body compiled only on demand would otherwise
    // reach the constant-pool check after its first call already skipped
    // the frame). See `opcode::dispatcher_possible`.
    crate::parse_hooks::note_source(input);
    crate::parser::static_outer_latch::note_mention(input);
    crate::parser::succeed_latch::note_mention(input);
    // Clear any stale parse warnings from previous/backtracked parses
    PARSE_WARNINGS.with(|w| w.borrow_mut().clear());
    VCS_CONFLICT_MARKERS.with(|m| m.borrow_mut().clear());
    soft_sorry::clear();
    // Consume the EVAL value-tail flag up front so any nested parse this
    // program triggers (module loads, ...) uses plain mainline semantics.
    let eval_value_tail = take_eval_value_tail();
    let outside_classes = EVAL_OUTSIDE_CLASSES.with(|f| f.replace(false)) || !eval_value_tail;
    let takes_no_methods = EVAL_TAKES_NO_METHODS.with(|f| f.replace(false)) || !eval_value_tail;
    let experimental = EVAL_EXPERIMENTAL.with(|f| f.replace(ExperimentalTraits::NONE));
    let suppress_sink = take_suppress_sink_warnings();
    let memo_enabled = parse_memo_enabled();
    if memo_enabled {
        expr::reset_expression_memo();
        primary::reset_primary_memo();
        stmt::reset_statement_memo();
    }
    // Give this parse its own memo generation, over `input`, so entries keyed
    // to `input` can never be confused with entries a nested parse stored for a
    // since-dropped buffer at the same address (see `memo::MemoKey`).
    let _memo_generation = memo::begin_buffer_generation(input);
    stmt::reset_user_subs();
    if experimental.cached {
        stmt::simple::enable_experimental_cached();
    }
    if experimental.will_complain {
        stmt::simple::enable_experimental_will_complain();
    }
    stmt::simple::register_preload_module_exports();
    apply_inherited_scopes();
    let _core_type_fold = core_type_fold::begin_unit();
    crate::trace::trace_log!("parse", "parser start memo={}", memo_enabled);
    primary::set_original_source(input);
    unclosed::reset();
    let source = input;
    let layout = unit_layout::Unit::begin();
    let _doc_unit = decl_doc::begin_unit(source);
    // A REPL line parsed in the language an earlier line left (`$?LANG`).
    stmt::simple::apply_slang_preseed().map_err(ParseFailure::new)?;
    let result = match stmt::program(source) {
        Ok((rest, mut stmts)) => {
            // The CORE type fold (ADR-0115) is settled once every scope's
            // bindings are known; the unit's passes then run statement by
            // statement (`unit_passes`, ADR-15760 slice 2d).
            stmt::simple::settle_core_type_fold();
            let mut passes =
                unit_passes::UnitPasses::new(eval_value_tail, suppress_sink, takes_no_methods);
            passes.commit_all(&mut stmts);
            // The unit's statement attempts are no longer needed.
            primary::take_statement_numbering();
            let rest_trimmed = rest.trim();
            if !rest_trimmed.is_empty() {
                let consumed = source.len() - rest.len();
                let near_offset = consumed + leading_ws_bytes(rest);
                let (line_num, col_num) = line_col_at_offset(source, near_offset);
                let context: String = rest_trimmed.chars().take(60).collect();
                let message = if context.starts_with('}') {
                    parse_result::UNEXPECTED_CLOSER.to_string()
                } else {
                    format!(
                        "Confused. parse error: unparsed input at line {}, column {}: {:?}",
                        line_num, col_num, context
                    )
                };
                let mut err = ParseFailure::with_location(
                    message,
                    RuntimeErrorCode::ParseUnparsed,
                    line_num,
                    col_num,
                );
                err.set_parse_pos(source[..near_offset].chars().count());
                unit_prefix::put(stmts, false);
                Err(err)
            } else {
                match settle_unit(source, passes, &mut stmts, outside_classes) {
                    Ok(()) => Ok((stmts, layout.finish(source))),
                    Err(refused) => {
                        unit_prefix::put(stmts, true);
                        Err(refused)
                    }
                }
            }
        }
        Err(e) => {
            let fatal = e.is_fatal();
            let err = render_parse_error(source, e);
            if fatal {
                // A fatal diagnosis is the answer outright: return before the
                // VCS-conflict override below, as this arm always has.
                return Err(err);
            }
            Err(err)
        }
    };

    // A VCS conflict marker is a compile-time error and takes precedence over
    // whatever the surrounding statements parsed to (rakudo reports it even when
    // the rest of the unit parses cleanly).
    let conflict_markers = take_vcs_conflict_markers();
    if !conflict_markers.is_empty() {
        return Err(build_vcs_conflict_error(&conflict_markers));
    }

    if memo_enabled && crate::trace::is_enabled("parse") {
        let (stmt_hits, stmt_misses, stmt_stores) = stmt::statement_memo_stats();
        let (expr_hits, expr_misses, expr_stores) = expr::expression_memo_stats();
        let (primary_hits, primary_misses, primary_stores) = primary::primary_memo_stats();
        crate::trace::trace_log!(
            "parse",
            "memo stats stmt[h/m/s]={}/{}/{} expr[h/m/s]={}/{}/{} primary[h/m/s]={}/{}/{}",
            stmt_hits,
            stmt_misses,
            stmt_stores,
            expr_hits,
            expr_misses,
            expr_stores,
            primary_hits,
            primary_misses,
            primary_stores
        );
    }

    result
}

/// The diagnostics of a unit whose statements all parsed, in the order the
/// parser reports them; with none, the unit is finished: its sink warnings,
/// declarator docs and term origins are published.
// Cost: O(w + n), w = sink warnings, n = size of the unit (term origins of a
// `.AST` parse only).
fn settle_unit(
    source: &str,
    mut passes: unit_passes::UnitPasses,
    stmts: &mut [Stmt],
    mainline: bool,
) -> Result<(), ParseFailure> {
    if let Some(line) = passes.whenever_out_of_scope()
        && !current_language_version_starts_with("6.c")
    {
        // A `whenever` outside a `supply`/`react` block is a compile-time
        // error in rakudo (X::Comp::WheneverOutOfScope) from 6.d on. Under
        // 6.c it is found dynamically: a sub doing `whenever` works when
        // called inside a supply/react and dies when it runs outside one
        // (Bailador, HTTP::Server::Ogre).
        return Err(build_whenever_out_of_scope_error(line));
    }
    if let Some(error) = stmt::simple::take_exporthow_error() {
        // A `use`d module's `EXPORTHOW` conflicts with a declarator
        // already in scope, or supersedes one that does not exist.
        return Err(build_exporthow_error(error));
    }
    passes.finish_scopes();
    if let Some(diag) = passes.scope_diagnostic() {
        // Redeclaring a lexical after referencing its outer binding in the
        // same scope (X::Redeclaration::Outer), or `my $x = $x`
        // (X::Syntax::Variable::Initializer), is a compile-time error.
        return Err(outer_redecl::scope_diagnostic_error(diag.clone()));
    }
    let whole = mainline && !in_fragment_parse() && !REGEX_CODE.with(std::cell::Cell::get);
    if let Some(error) = private_calls::refuse(source, stmts, whole) {
        // A private call to a method its class does not have, or that names
        // no class.
        return Err(render_parse_error(source, error));
    }
    if let Some(error) = settle_soft_sorries(source, passes.has_check()) {
        // A "sorry" of the grammar no compile-phase code can observe
        // is the answer outright, as it always was.
        return Err(render_parse_error(source, error));
    }
    if let Some(error) = passes.publish_warnings(stmts) {
        // `use fatal` makes errors of the worries in its scope.
        return Err(error);
    }
    decl_doc::finish_unit();
    // Every decision the parser and its whole-unit passes make
    // about the unit's terms is made: they can carry where they
    // were written now.
    term_origins::attach(stmts);
    Ok(())
}

/// The grammar's "sorries" found by a parse that otherwise succeeded
/// (`soft_sorry`). A unit with a `CHECK` phaser that is being compiled queues
/// them on the unit, where its compile phase reports them after the phaser ran,
/// as rakudo does; for any other parse the first is returned, to be raised at
/// once.
// Cost: O(p + l), p = sorries found, l = length of the line each is on.
fn settle_soft_sorries(source: &str, has_check: bool) -> Option<PError> {
    let mut pending = soft_sorry::take();
    if pending.is_empty() {
        return None;
    }
    if !has_check {
        return pending.into_iter().next();
    }
    let mut queued = Vec::new();
    for error in &pending {
        let (Some(exception), Some(remaining)) = (&error.exception, error.remaining_len) else {
            return pending.into_iter().next();
        };
        let at = source.len().saturating_sub(remaining);
        queued.push((exception, at));
    }
    for (exception, at) in queued {
        if !crate::parse_hooks::queue_parse_sorry(exception, source, at) {
            return pending.drain(..).next();
        }
    }
    None
}

/// Like `parse_program`, but pre-registers operator sub names so the parser
/// recognizes them during EVAL.
pub fn parse_program_with_operators_and_user_subs(
    input: &str,
    operator_names: &[String],
    caller_operators: &CallerOperators,
    user_sub_names: &[String],
    user_type_names: &std::sync::Arc<stmt::simple::CallerTypes>,
    user_value_term_names: &[String],
) -> Result<(Vec<Stmt>, Option<String>), ParseFailure> {
    // Set pre-seed operators before calling parse_program.
    // parse_program will call reset_user_subs, then we re-register after.
    stmt::set_eval_operator_preseed(operator_names.to_vec());
    stmt::set_eval_caller_operators(caller_operators.clone());
    stmt::set_eval_user_sub_preseed(user_sub_names.to_vec());
    stmt::set_eval_user_type_preseed(Some(std::sync::Arc::clone(user_type_names)));
    stmt::set_eval_user_value_term_preseed(user_value_term_names.to_vec());
    // EVAL'd code is compiled under the *calling* unit's language revision, not
    // the 6.d default a fresh compilation unit gets (rakudo: `use v6.e.PREVIEW;
    // EVAL 'sprintf("%#x", -256)'` is `-0x100`). Seed the nested parse with it and
    // put ours back afterwards, so a `use vX` inside the EVAL'd string stays
    // lexical to that string.
    let saved_language_version = stmt::simple::current_language_version();
    stmt::set_eval_language_version_preseed(Some(saved_language_version.clone()));
    // Every caller of this entry point evaluates the parsed unit for its value
    // (EVAL / EVAL :check / throws-like code strings), so the final statement
    // is a return position, not sink context.
    set_eval_value_tail();
    let result = parse_program_unfinalized(input);
    EVAL_PACKAGES.with(|p| p.borrow_mut().take());
    stmt::set_eval_operator_preseed(Vec::new());
    stmt::set_eval_caller_operators(CallerOperators::default());
    stmt::set_eval_user_sub_preseed(Vec::new());
    stmt::set_eval_user_type_preseed(None);
    stmt::set_eval_user_value_term_preseed(Vec::new());
    stmt::set_eval_language_version_preseed(None);
    stmt::simple::set_current_language_version(&saved_language_version);
    result
}

/// Run `parse` with the running unit's language revision as the one the nested
/// unit starts from, as an EVAL's does (`Str.AST`).
// Cost: O(1) besides `parse`.
pub(crate) fn with_inherited_language_version<T>(parse: impl FnOnce() -> T) -> T {
    let version = stmt::simple::current_language_version();
    stmt::set_eval_language_version_preseed(Some(version.clone()));
    let result = parse();
    stmt::set_eval_language_version_preseed(None);
    stmt::simple::set_current_language_version(&version);
    result
}

/// Parse a regex code block's body (`{ ... }`, `<?{ ... }>`) at match time, when
/// the regex was not lowered from its parse-time source tree and only the code
/// string is left. `user_sub_names` are the routines the running program has
/// declared, seeded like an EVAL's so a listop call with a glued prefix
/// argument (`dec ~$/`) parses as `dec(~$/)` rather than `dec() ~ $/` (#11616).
/// `terms` are the sigilless names the pattern itself declares (`:my \dd`, a
/// `token x(\dd)`), which hide a built-in of the same name.
/// Unlike an EVAL the body keeps plain sink semantics and the enclosing
/// unit's language revision.
pub fn parse_regex_code_with_user_subs(
    input: &str,
    user_sub_names: &[String],
    terms: &[String],
) -> Result<(Vec<Stmt>, Option<String>), ParseFailure> {
    stmt::set_eval_user_sub_preseed(user_sub_names.to_vec());
    let saved_language_version = stmt::simple::current_language_version();
    let nested = REGEX_CODE.with(|flag| flag.replace(true));
    stmt::set_eval_user_value_term_preseed(terms.to_vec());
    // A math constant that `terms` hides is still a word here.
    let result = parse_program_unfinalized(input).and_then(|(stmts, finish)| {
        Ok((
            crate::rakuast::frontend::finish_parse_time_statements(stmts)?,
            finish,
        ))
    });
    REGEX_CODE.with(|flag| flag.set(nested));
    stmt::set_eval_user_value_term_preseed(Vec::new());
    stmt::set_eval_user_sub_preseed(Vec::new());
    stmt::simple::set_current_language_version(&saved_language_version);
    result
}

/// Whether the text being parsed is the code block of a regex, on its own
/// ([`parse_regex_code_with_user_subs`]).
// Cost: O(1).
pub(crate) fn parses_regex_code() -> bool {
    REGEX_CODE.with(std::cell::Cell::get)
}

/// Like `parse_program_partial`, but pre-registers operator sub names so the
/// parser recognizes them during EVAL.  Used to extract BEGIN phasers from
/// code that fails to parse completely.
pub fn parse_program_partial_with_operators(
    input: &str,
    operator_names: &[String],
    caller_operators: &CallerOperators,
) -> (Vec<Stmt>, Option<String>) {
    stmt::set_eval_operator_preseed(operator_names.to_vec());
    stmt::set_eval_caller_operators(caller_operators.clone());
    stmt::set_eval_user_sub_preseed(Vec::new());
    // Same revision inheritance as `parse_program_with_operators_and_user_subs`:
    // this scans EVAL'd code, so it compiles under the caller's language version.
    stmt::set_eval_language_version_preseed(Some(stmt::simple::current_language_version()));
    let result = parse_program_partial(input);
    stmt::set_eval_operator_preseed(Vec::new());
    stmt::set_eval_caller_operators(CallerOperators::default());
    stmt::set_eval_user_sub_preseed(Vec::new());
    stmt::set_eval_language_version_preseed(None);
    result
}

/// Best-effort parse: keeps every statement that parsed, skips the ones that
/// did not, and reports each skipped one as a rendered `ParseFailure`.
///
/// Used for loading `.rakumod` modules that may contain syntax mutsu does not
/// yet support (which wants only the statements — see [`parse_program_partial`])
/// and by the analysis frontend, which wants the errors too: a document being
/// edited is broken most of the time, and everything downstream of the first
/// failure is still worth analysing (ADR-0065 S3).
///
/// The statements that parsed are finalized like any
/// unit's; a unit that does not finalize yields no statements and its
/// refusal among the errors.
pub fn parse_program_recovering(input: &str) -> (Vec<Stmt>, Option<String>, Vec<ParseFailure>) {
    let (stmts, finish_content, mut errors) = parse_program_recovering_unfinalized(input);
    match crate::rakuast::frontend::finish_unit(stmts) {
        Ok(lowered) => (lowered, finish_content, errors),
        Err(refusal) => {
            errors.push(refusal);
            (Vec::new(), finish_content, errors)
        }
    }
}

pub(crate) fn parse_program_recovering_unfinalized(
    input: &str,
) -> (Vec<Stmt>, Option<String>, Vec<ParseFailure>) {
    let _origins = term_origins::begin(true);
    let memo_enabled = parse_memo_enabled();
    if memo_enabled {
        expr::reset_expression_memo();
        primary::reset_primary_memo();
        stmt::reset_statement_memo();
    }
    // Fresh memo generation for this nested parse of a (usually short-lived)
    // buffer; the guard restores the enclosing parse's generation on return so
    // the entries this parse stored can never leak into the outer parse via
    // allocator address reuse (see `memo::MemoKey`).
    let _memo_generation = memo::begin_buffer_generation(input);
    // This is a best-effort nested sub-parse (module export scan / EVAL / pseudo
    // package). It must not leak the scanned source's `use vX` pragma into the
    // caller: `reset_user_subs` resets the language version to the 6.d default and
    // the nested parse then adopts whatever pragma `input` declares, so without a
    // restore a `use SomeModule` in a `use v6.e.PREVIEW` program silently dropped
    // the caller back to 6.d for every later version-gated behavior (sprintf flag
    // semantics, submethod dispatch, ...). Snapshot before the reset.
    let saved_language_version = stmt::simple::current_language_version();
    stmt::reset_user_subs();
    // It must not leave `ORIGINAL_SOURCE` pointing at `input` either — once
    // `input` (often a temporary module String) is dropped, the enclosing parse's
    // `current_line_number` would fall back to 1 for every statement. Snapshot the
    // caller's source state and restore it before returning.
    let saved_source_state = primary::snapshot_source_state();
    primary::set_original_source(input);
    unclosed::reset();
    // Its offsets are into `input`, not the enclosing unit's source: keep its
    // declarator comments out of the enclosing unit's doc table.
    let _doc_unit = decl_doc::mute_unit();
    let source = input;
    let layout = unit_layout::Unit::begin();
    let (mut stmts, skipped) = stmt::stmt_list_partial(source);
    let finish_content = layout.finish(source);
    stmt::trace::number_statements(&mut stmts);
    let errors = skipped
        .into_iter()
        .map(|e| render_parse_error(source, e))
        .collect();
    primary::restore_source_state(saved_source_state);
    stmt::simple::set_current_language_version(&saved_language_version);
    (stmts, finish_content, errors)
}

/// Best-effort parse, keeping the statements that parsed and dropping the rest.
/// See [`parse_program_recovering`] for the variant that also reports what it
/// could not parse.
pub fn parse_program_partial(input: &str) -> (Vec<Stmt>, Option<String>) {
    let (stmts, finish_content, _errors) = parse_program_recovering(input);
    (stmts, finish_content)
}

/// [`parse_program_partial`] without the finalization, for a scan made in the
/// middle of another unit's parse (a `use`d module's declarations): the
/// finalization would run the lowering inside that parse, and the scan reads the
/// declarations off the parser's own tree.
pub fn parse_program_partial_unfinalized(input: &str) -> (Vec<Stmt>, Option<String>) {
    let (stmts, finish_content, _errors) = parse_program_recovering_unfinalized(input);
    (stmts, finish_content)
}

/// Lowering of parser results for the tests that assert the executable shape
/// (the tree the compiler sees) of a construct the parser keeps in its RakuAST
/// shape.
#[cfg(test)]
pub mod test_lower {
    use crate::ast::{Expr, Stmt};

    // Cost: O(n), n = size of the statements.
    pub fn stmts(stmts: Vec<Stmt>) -> Vec<Stmt> {
        crate::rakuast::frontend::finish_unit(stmts).expect("the statements finalize")
    }

    // Cost: O(n), n = size of the statement.
    pub fn stmt(stmt: Stmt) -> Stmt {
        let mut lowered: Vec<Stmt> = stmts(vec![stmt])
            .into_iter()
            .filter(|s| !matches!(s, Stmt::SetLine(..)))
            .collect();
        assert_eq!(lowered.len(), 1, "one statement lowers to one: {lowered:?}");
        lowered.remove(0)
    }

    // Cost: O(n), n = size of the expression.
    pub fn expr(expr: Expr) -> Expr {
        match stmt(Stmt::Expr(expr)) {
            Stmt::Expr(expr) => expr,
            other => panic!("an expression lowers to an expression statement: {other:?}"),
        }
    }
}

#[cfg(test)]
#[path = "spelling_mode_tests.rs"]
mod spelling_mode_tests;

#[cfg(test)]
mod tests {
    use super::parse_program;
    use crate::ast::parse_failure::RuntimeErrorCode;
    use crate::ast::{Expr, Stmt};

    /// Filter out SetLine statements from parsed output for test assertions.
    fn filter_setline(stmts: Vec<Stmt>) -> Vec<Stmt> {
        stmts
            .into_iter()
            .filter(|s| !matches!(s, Stmt::SetLine(..)))
            .collect()
    }

    #[test]
    fn parse_program_reports_line_and_column_for_unparsed_input() {
        let err = parse_program("}").unwrap_err();
        assert!(err.message.contains("Unexpected closing bracket"));
        assert!(matches!(err.code(), Some(RuntimeErrorCode::ParseUnparsed)));
        assert_eq!(err.line(), Some(1));
        assert_eq!(err.column(), Some(1));
    }

    #[test]
    fn unguarded_parser_thread_returns_a_catchable_nesting_error() {
        let source = format!("{}1{}", "(".repeat(64), ")".repeat(64));
        let err = std::thread::Builder::new()
            .stack_size(64 * 1024 * 1024)
            .spawn(move || parse_program(&source).unwrap_err())
            .unwrap()
            .join()
            .unwrap();
        assert!(err.message.contains("Too deep recursion"), "{err:?}");
    }

    #[test]
    fn parse_program_reports_line_and_column_for_parse_error() {
        // `ok(,)` used to be the input here, but a comma in term position now
        // has its own diagnosis (`X::Syntax::InfixInTermPosition`, pinned by
        // `parse_program_reports_infix_in_term_position` below), so this case
        // needs input that genuinely has no better description than "confused".
        let err = parse_program("say 1;\nsay 5 !! 3").unwrap_err();
        assert!(err.message.contains("line 2"));
        assert!(err.message.contains("column"));
        assert!(err.message.contains("parse error"));
        assert!(matches!(err.code(), Some(RuntimeErrorCode::ParseExpected)));
        assert_eq!(err.line(), Some(2));
    }

    #[test]
    fn parse_program_reports_infix_in_term_position() {
        let err = parse_program("say 1;\nok(,)").unwrap_err();
        assert!(
            err.message
                .contains("Preceding context expects a term, but found infix , instead."),
            "{}",
            err.message
        );
        assert_eq!(err.line(), Some(2));
    }

    #[test]
    fn parse_program_unparsed_column_skips_leading_whitespace() {
        let err = parse_program("say 1;\n   }").unwrap_err();
        assert_eq!((err.line(), err.column()), (Some(2), Some(4)));
    }

    #[test]
    fn parse_program_reports_a_call_without_its_method() {
        let err = parse_program("$x.").unwrap_err();
        assert!(
            err.message.contains("Malformed postfix call"),
            "{}",
            err.message
        );
    }

    #[test]
    fn parse_program_accepts_corner_bracket_string_in_listop_call() {
        let src = "sub f($a, $b, $c) { }\nf ｢say 42｣, {:out(\"ok\")}, 'msg';";
        let (stmts, _) = parse_program(src).unwrap();
        let stmts = filter_setline(stmts);
        assert_eq!(stmts.len(), 2);
        match &stmts[1] {
            Stmt::Expr(Expr::Call { name, args, .. }) => {
                assert_eq!(*name, crate::sym!("f"));
                assert_eq!(args.len(), 3);
                assert!(
                    matches!(&args[0], Expr::Literal(v) if matches!(v.view(), crate::ast::LitView::Str(s) if s == "say 42"))
                );
                assert!(matches!(&args[1], Expr::Hash(..)));
                assert!(
                    matches!(&args[2], Expr::Literal(v) if matches!(v.view(), crate::ast::LitView::Str(s) if s == "msg"))
                );
            }
            other => panic!("expected function call expression, got {other:?}"),
        }
    }

    #[test]
    fn parse_program_accepts_french_quote_word_list() {
        let src = "my @target = $*DISTRO.is-win ?? «/c \"\"» !! '/dev/null';";
        let (stmts, _) = parse_program(src).unwrap();
        let stmts = filter_setline(stmts);
        assert_eq!(stmts.len(), 1);
    }

    #[test]
    fn parse_program_accepts_double_angle_quote_word_list_with_quoted_word() {
        let src = "my @str = <<do gjump sover \"\\r\\nth\" elaz yfo x>>;";
        let (stmts, _) = parse_program(src).unwrap();
        let stmts = filter_setline(stmts);
        assert_eq!(stmts.len(), 1);
        let Stmt::VarDecl { expr, .. } = &stmts[0] else {
            panic!("expected VarDecl")
        };
        // The executing parse lowers a word quote to the runtime's word list.
        let items = match expr {
            Expr::ArrayLiteral(items) => items,
            Expr::Call { args, .. } => args,
            _ => panic!("expected list expression"),
        };
        assert_eq!(items.len(), 7);
        assert!(matches!(
            &items[3],
            Expr::Literal(v) if matches!(v.view(), crate::ast::LitView::Str(s) if s == "\r\nth")
        ));
    }

    #[test]
    fn parse_program_accepts_french_quote_word_list_with_interpolation() {
        let src =
            r#"subtest 'x' => { with Proc::Async.new: «"$*EXECUTABLE" -e "print 'ok'"» { } };"#;
        let (stmts, _) = parse_program(src).unwrap();
        let stmts = filter_setline(stmts);
        assert_eq!(stmts.len(), 1);
    }

    #[test]
    fn parse_program_does_not_bind_with_statement_across_newline_as_modifier() {
        let src = r#"
{
    my $proc = Proc::Async.new($*EXECUTABLE, '-e', '$*OUT.write(Blob.new(65, 66, 67, 13, 10))');
    my $result = '';
    $proc.stdout.tap({ $result ~= $_ });
    await $proc.start;
}
with Proc::Async.new: :out, ($*EXECUTABLE, '-e'), 'say "pass"' {
    .stdout.tap: { }
}
"#;
        let (stmts, _) = parse_program(src).unwrap();
        let stmts = filter_setline(stmts);
        assert_eq!(stmts.len(), 2);
    }

    #[test]
    fn parse_program_accepts_unicode_single_quoted_regex_atoms() {
        let src = r#"
	ok("ab/cd" ~~ m/ab ‘/’ c d/, "curly single quote");
	ok("ab/cd" ~~ m/ab ‚/’ c d/, "low-high single quote");
	ok("ab/cd" ~~ m/ab ‚/’ c d/, "low-curly single quote");
	ok("ab/cd" ~~ m/ab ｢/｣ c d/, "corner quote");
	"#;
        let (stmts, _) = parse_program(src).unwrap();
        let stmts = filter_setline(stmts);
        assert_eq!(stmts.len(), 4);
    }

    #[test]
    fn parse_program_accepts_unicode_and_ascii_minus_angle_complex_in_is_deeply() {
        let src = "use Test;\nis-deeply −<42+2i>, -<42+2i>, 'prefix, Complex';";
        let (stmts, _) = parse_program(src).unwrap();
        let stmts = filter_setline(stmts);
        assert_eq!(stmts.len(), 2);
    }

    #[test]
    fn parse_program_accepts_test_call_with_bracket_metaop_assign_argument() {
        let src = r#"use Test; my $y = 5; is $y [R/]= 1, 1/5, "[R/]= works correctly (1)";"#;
        let parsed = parse_program(src);
        assert!(parsed.is_ok(), "{parsed:?}");
    }

    #[test]
    fn parse_program_accepts_reverse_roast_block() {
        let src = r#"
use Test;
{
    my $y = 5;
    is $y [R/]= 1, 1/5, '[R/]= works correctly (1)';
    sub r2cf(Rat $x is copy) {
        gather $x [R/]= 1 while ($x -= take $x.floor) > 0
    }
}
"#;
        let parsed = parse_program(src);
        assert!(parsed.is_ok(), "{parsed:?}");
    }

    #[test]
    fn parse_program_accepts_q_to_quoted_delim_inside_call_then_method() {
        let src = r#"
my @precompiled = Test::Util::run( "use lib x\n" ~ q:to"--END--").lines;
    for <C A B> {
        say 1;
    }
    --END--
say @precompiled.elems;
"#;
        let parsed = parse_program(src);
        assert!(parsed.is_ok(), "{parsed:?}");
    }

    #[test]
    fn parse_program_accepts_listop_q_concat_argument_for_user_sub() {
        let src = r#"
sub is_run($a, $b, $c) { }
is_run q<use lib '> ~ $pkg-path ~ q<'; use GH2897-B; (^3).map( { my-counter } ).join(",").print>,
       { :err(''), :out('0,1,2'), :status => 0 },
       'closure is preserved after deserialzation';
"#;
        let parsed = parse_program(src);
        assert!(parsed.is_ok(), "{parsed:?}");
    }

    #[test]
    fn parse_program_accepts_named_sub_literal_in_statement_modifier_for_argument() {
        let src = r#"use Test; is ((sub r { "OH HAI" })() for 5), "OH HAI";"#;
        let parsed = parse_program(src);
        assert!(parsed.is_ok(), "{parsed:?}");
    }

    #[test]
    fn parse_program_accepts_named_sub_literal_with_traits_in_expression_context() {
        let src = r#"my &f = sub named is rw { 42 }; say f();"#;
        let parsed = parse_program(src);
        assert!(parsed.is_ok(), "{parsed:?}");
    }

    #[test]
    fn parse_program_accepts_postfix_for_after_hash_index_default_assign() {
        let src = r#"my @a = <a b c>; my %h; %h{.value} //= .key for @a.pairs;"#;
        let parsed = parse_program(src);
        assert!(parsed.is_ok(), "{parsed:?}");
    }

    #[test]
    fn parse_program_rejects_explicit_do_block_with_postfix_for() {
        let src = r#"my $i; do { $i++ } for 1..3;"#;
        let err = parse_program(src).expect_err("expected do...for parse error");
        // The class lives in the attached exception object, not in the message
        // text — see `PError::obsolete`.
        let class = err
            .exception
            .as_ref()
            .map_or(String::new(), |ex| ex.class_name().to_string());
        assert_eq!(class, "X::Obsolete", "{err:?}");
    }

    #[test]
    fn parse_program_accepts_leading_dot_decimal_with_postfix_and_method_in_listop_args() {
        let src = r#"use Test; sub postfix:<R>($x) { $x.FatRat }; isa-ok .88888888888R.WHAT, FatRat, 'leading-dot decimal with postfix/method in args';"#;
        let parsed = parse_program(src);
        assert!(parsed.is_ok(), "{parsed:?}");
    }

    #[test]
    fn parse_program_stops_user_sub_args_before_loose_and() {
        let src = r#"sub isfive(*@args) { }; isfive 5 and isfive 5;"#;
        let (stmts, _) = parse_program(src).unwrap();
        let stmts = filter_setline(stmts);
        match &stmts[1] {
            Stmt::Expr(Expr::Binary {
                left, op, right, ..
            }) => {
                assert_eq!(*op, crate::token_kind::TokenKind::AndWord);
                match left.as_ref() {
                    Expr::Call { name, args, .. } => {
                        assert_eq!(name.resolve(), "isfive");
                        assert_eq!(args.len(), 1);
                        assert!(
                            matches!(&args[0], Expr::Literal(v) if matches!(v.view(), crate::ast::LitView::Int(5)))
                        );
                    }
                    other => panic!("expected lhs call, got {other:?}"),
                }
                match right.as_ref() {
                    Expr::Call { name, args, .. } => {
                        assert_eq!(name.resolve(), "isfive");
                        assert_eq!(args.len(), 1);
                        assert!(
                            matches!(&args[0], Expr::Literal(v) if matches!(v.view(), crate::ast::LitView::Int(5)))
                        );
                    }
                    other => panic!("expected rhs call, got {other:?}"),
                }
            }
            other => panic!("expected binary and expression, got {other:?}"),
        }
    }

    #[test]
    fn parse_program_keeps_comparison_inside_user_sub_arg() {
        let src = r#"sub foo($x) { }; foo 3 != 3;"#;
        let (stmts, _) = parse_program(src).unwrap();
        let stmts = filter_setline(stmts);
        match &stmts[1] {
            Stmt::Expr(Expr::Call { name, args, .. }) => {
                assert_eq!(name.resolve(), "foo");
                assert_eq!(args.len(), 1);
                assert!(matches!(
                    args[0],
                    Expr::Binary {
                        op: crate::token_kind::TokenKind::BangEq,
                        ..
                    }
                ));
            }
            other => panic!("expected foo call, got {other:?}"),
        }
    }

    #[test]
    fn parse_program_keeps_eq_inside_named_unary_arg() {
        let src = r#"uc "a" eq "A";"#;
        let (stmts, _) = parse_program(src).unwrap();
        let stmts = filter_setline(stmts);
        match &stmts[0] {
            Stmt::Expr(Expr::Call { name, args, .. }) => {
                assert_eq!(name.resolve(), "uc");
                assert_eq!(args.len(), 1);
                assert!(matches!(
                    args[0],
                    Expr::Binary {
                        op: crate::token_kind::TokenKind::Ident(ref op),
                        ..
                    } if op == "eq"
                ));
            }
            other => panic!("expected uc call, got {other:?}"),
        }
    }

    #[test]
    fn parse_program_imports_inline_operator_precedence_metadata() {
        let src = r#"
module RT128042 {
    multi infix:<§>($,$) is tighter(&[+]) is export { 0 };
}
import RT128042;
is (1 + 2 § 3), 1, "x";
"#;
        let (stmts, _) = parse_program(src).unwrap();
        let stmts = filter_setline(stmts);
        match &stmts[2] {
            Stmt::Expr(Expr::Call { name, args, .. }) => {
                assert_eq!(name.resolve(), "is");
                match args[0].peel_parens() {
                    Expr::Binary {
                        left, op, right, ..
                    } => {
                        assert!(
                            matches!(left.as_ref(), Expr::Literal(v) if matches!(v.view(), crate::ast::LitView::Int(1)))
                        );
                        assert_eq!(*op, crate::token_kind::TokenKind::Plus);
                        assert!(matches!(
                            right.as_ref(),
                            Expr::InfixFunc { name, .. } if name == "§"
                        ));
                    }
                    other => panic!("expected additive expression, got {other:?}"),
                }
            }
            other => panic!("expected is call, got {other:?}"),
        }
    }
}
