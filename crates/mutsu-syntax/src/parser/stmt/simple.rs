use std::cell::RefCell;
use std::collections::{HashMap, HashSet};

use super::super::expr::expression;
use super::super::helpers::{is_loop_label_name, skip_balanced_parens, ws, ws1};
use super::super::parse_result::{PError, PResult, merge_expected_messages, opt_char, parse_char};

use crate::ast::{Expr, PhaserKind, Stmt};
use crate::symbol::Symbol;

/// The type names an `EVAL`'s calling unit declares (ADR-22586 D2): built
/// and cached by the runtime, shared by every parse that seeds from them.
pub type CallerTypes = rustc_hash::FxHashSet<String>;

pub(super) use super::simple_expr_stmt::{expr_stmt, let_stmt, temp_stmt};

use super::{
    block, ident, is_stmt_modifier_keyword, keyword, parse_comma_or_expr_item_no_word_logical,
    parse_statement_modifier, parse_stmt_call_args_no_paren, parse_stmt_call_args_paren, statement,
};

// Themed submodules. This file is the facade: it owns the parser-state statics
// and shared types, declares the submodules, and re-exports each moved function
// at its original visibility so external callers (`simple::<name>`) are unchanged.
pub(in crate::parser) mod begin_at_parse;
mod begin_declares;
mod begin_package_ours;
pub(in crate::parser) mod begin_scope_enums;
pub(in crate::parser) mod begin_scope_multis;
pub(in crate::parser) mod begin_scope_subs;
pub(in crate::parser) mod begin_scope_vars;
mod begin_strict;
mod begin_trace;
mod begin_var_traits;
mod compile_consts;
mod scan_trace;
pub(in crate::parser) use scan_trace::trace_scan_gap;
mod compose_at_parse;
pub(in crate::parser) use begin_scope_enums::note_lexical_enum;
pub(in crate::parser) use begin_scope_vars::note_composed_lexical_type;
pub(in crate::parser) use begin_scope_vars::scope_code_var_names;
pub(in crate::parser) use begin_scope_vars::scope_lexical_types;
pub(in crate::parser) use compose_at_parse::{
    compose_observable, compose_observable_reason, compose_outcome, composed_type_names,
    composes_at_parse, does_running_role, enum_composes_at_parse, first_package_declaration,
    forget_composed_role, lexical_class_site_key, lexical_subset_site_key, nested_parent_rebound,
    note_compose_outcome, note_composed_role, role_bodies_at_parse,
};
mod control_stmts;
mod io_stmts;
mod l10n;
mod lib_paths;
mod module_exports;
mod outer_vars;
mod pragma_preseed;
mod precomp_pragma;
mod prologue_effects;
mod qualified_routines;
mod registry;
mod slang_hooks;
mod slang_lang;
mod slang_modes;
mod slang_multiness;
mod slang_use;
mod slang_wrapper_block;
mod user_ops;
pub use begin_at_parse::UnitNames;
pub(in crate::parser) use begin_at_parse::{
    UnitBeginValue, at_line_of, compose_with_role_bodies, for_trait_of, import_unit_use,
    install_unit_sub_for, note_parse_time_use, note_type_traits, note_unit_prologue_effects_of,
    note_unit_sub, restore_parse_time_uses, restore_unit_effects_seen,
    restore_unit_state_keeping_begin_values, run_unit_begin_value, run_unit_will_begins,
    take_parse_time_uses, take_unit_effects_seen, unit_declares_nothing, unit_declares_var,
    unit_names, unit_pad_models_declarations, unit_parse_time_uses, unit_require_stubs,
    unit_var_value_at_parse,
};
pub(in crate::parser) use begin_trace::trace_effect_reason;
use begin_var_traits::innermost_role_body;
pub(in crate::parser) use begin_var_traits::{enter_role_body, run_var_traits};
pub(in crate::parser) use outer_vars::note_scope_var_decl;
pub use outer_vars::visible_scope_vars;
pub(in crate::parser) use qualified_routines::{is_qualified_routine, note_our_routine};

// `pub` re-exports.
pub use lib_paths::{
    clear_parser_lib_paths, set_parser_lib_paths, set_parser_lib_paths_with_bundle,
    set_parser_module_unit, set_parser_preload_modules, set_parser_program_path,
    set_parser_source_file,
};
pub use lib_paths::{
    fold_use_lib_path, note_unapplied_parse_time_lib_path, parser_lib_paths_unchanged,
    parser_module_unit, parser_source_file, try_add_parse_time_lib_path, use_lib_args,
};

// `pub(crate)` re-exports.
pub use compile_consts::is_imported_function;
pub use l10n::{
    L10nVocabulary, l10n_active, l10n_adverb_alias, l10n_alias, l10n_canonical_keyword,
    l10n_match_infix, l10n_match_keyword, l10n_named_alias, set_l10n_preseed, set_l10n_vocabulary,
};
pub use precomp_pragma::source_has_no_precompilation;
pub use registry::{
    DeclareKeyword, declare_keyword_is_role, declare_keyword_names, register_declare_keyword,
    register_scoped_supersede_keyword, superseded_declarator,
};
pub use registry::{ExportHowError, take_exporthow_error};
pub use registry::{
    current_language_version, current_language_version_starts_with, set_current_language_version,
};
pub use registry::{record_unit_sub_source, unit_sub_source};
pub use slang_modes::{
    RECOGNIZED_PRODUCTION_OVERRIDES, SlangModes, apply_slang_rule_override, set_slang_modes,
    slang_modes, slang_spaced_call, slang_use_if_adverb,
};

// `pub(super)` re-exports.
pub(in crate::parser::stmt) use control_stmts::block_is_operand;
pub(in crate::parser) use control_stmts::{
    block_stmt, catch_stmt, control_stmt, die_stmt, goto_stmt, known_call_stmt, last_stmt,
    next_stmt, phaser_stmt, phaser_term, redo_stmt, return_stmt, take_stmt,
};
pub(super) use io_stmts::{note_stmt, print_stmt, put_stmt, say_stmt};

// `pub(in crate::parser)` re-exports.
pub(in crate::parser) use compile_consts::note_slang_activation_scope;
pub(in crate::parser) use compile_consts::{
    anon_state_is_per_call, clear_current_scope_self_available, current_scope_anon_state_count,
    current_scope_anon_state_names_from, current_scope_is_routine_body, enable_experimental_cached,
    enable_experimental_will_complain, experimental_cached_enabled,
    experimental_will_complain_enabled, finish_block_anon_states, is_test_assertion_callable,
    lookup_compile_time_constant, lookup_enum_value_text, lookup_export_tag_constant,
    lookup_int_constant, lookup_literal_constant, lookup_operator_constant,
    lookup_static_list_constant, mark_current_scope_routine_body,
    mark_current_scope_self_available, note_computed_constant, pop_scope, prepend_anon_state_decls,
    push_scope, push_scope_without_params, quoted_newline, record_anon_state_name,
    register_compile_time_constant, register_enum_value_text, register_export_tag_constant,
    register_int_constant, register_literal_constant, register_loaded_use_exports,
    register_operator_constant, register_static_list_constant, register_use_exports,
    register_use_exports_deferring_routines, restore_worries, sees_computed_constant,
    self_available, set_quoted_newline, set_trace_pragma, suppress_worries, trace_pragma_active,
    truncate_current_scope_anon_states, worries_suppressed,
};
pub(in crate::parser) use control_stmts::is_known_call;
pub(in crate::parser) use l10n::{l10n_vocabulary_snapshot, restore_l10n_vocabulary};
pub(in crate::parser) use lib_paths::{parser_lib_paths, register_preload_module_exports};
pub use module_exports::exported_types::{
    scanned_exported_types, scanned_hook_native_named_types, scanned_hook_reexport_type_keys,
    scanned_hook_type_keys,
};
pub use module_exports::exported_vars::{
    ExportedVar, exports_unlisted_vars, scanned_exported_vars, scanned_exported_vars_complete,
};
pub(in crate::parser) use module_exports::installed_names::{
    InstalledName, exported_under, installed_by, of_package,
};
pub use module_exports::module_declared_types;
pub use module_exports::{CanonicalScans, TEST_EXPORTS, canonical_export_scans};
pub(in crate::parser) use module_exports::{
    import_inline_module_exports, import_inline_module_terms, module_activates_slang,
    note_type_index_incomplete, register_import_tags, register_inline_module_exports,
    register_inline_module_terms, register_module_exports, register_module_type_names,
    scanned_module_value_terms, source_declares_export_hook, type_index_is_complete,
};
pub use module_exports::{register_loaded_unit_facts, register_module_exports_with_tags};
pub use pragma_preseed::CallerOperators;
/// Crate-wide for the compiler's `is_definite_return_spec` too: an imported
/// `constant` may be a type alias the parser cannot see through (#11706).
pub use pragma_preseed::{MATH_CONSTANTS, is_imported_value_term, names_math_constant};
pub(in crate::parser) use pragma_preseed::{
    allows_augment, cached_type_names, current_attributes_pragma, current_variables_pragma,
    fatal_pragma, has_type_in_package, imported_type_constant_names, imported_value_term_names,
    is_routine_type_capture, is_user_declared_enum_type, monkey_typing_pragma,
    note_import_export_hook, nqp_pragma, parses_eval, perl5_isms, push_package_path,
    register_imported_enum_type, register_imported_enum_value, register_imported_type,
    register_imported_type_constant, register_imported_value_term, register_type_capture,
    register_unparametric_type, register_user_enum_type, register_user_enum_value,
    register_user_type, reset_package_path, set_attributes_pragma, set_eval_caller_operators,
    set_eval_operator_preseed, set_eval_user_sub_preseed, set_eval_user_type_preseed,
    set_eval_user_value_term_preseed, set_fatal_pragma, set_monkey_typing_pragma, set_nqp_pragma,
    set_perl5_isms, set_variables_pragma, takes_no_type_argument,
};
pub(in crate::parser) use pragma_preseed::{
    enter_unnamed_package_body, hides_used_type, in_package_body, in_unit_module_body,
    in_unnamed_package_body, note_anonymous_package, note_package_declared, note_unit_declared,
    note_unit_package, note_unit_role, package_declared, restore_unit_package,
    snapshot_unit_package, statement_package, take_package_body_next, unit_uses_type,
};
pub use pragma_preseed::{
    has_trait_handler, is_extended_user_sub_base, is_user_declared_sub, parse_scope_declares,
    term_keywords_shadowable, visible_user_infix_subs,
};
/// Crate-wide (not just `pub(in crate::parser)` like its siblings above): the
/// compiler's `is_definite_return_spec` twin needs this parse-time enum-value
/// registry too (#8022), and has no interpreter to consult instead. Same for
/// the user-type registry (`is_user_declared_type`): a lowercase-named user
/// `subset` in a `--> Type` return type must be classified as a type
/// constraint rather than a definite return value, independent of runtime
/// sub-hoisting order (#8657).
pub use pragma_preseed::{is_user_declared_enum_value, is_user_declared_type};
pub use registry::lookup_custom_infix_precedence;
pub(in crate::parser) use registry::{
    builtin_infix_level, declare_keywords_snapshot, declared_level, declared_loop_label_value,
    declared_word_level_infix, is_declared_loop_label, lookup_op_prec, lookup_postfix_precedence,
    lookup_prefix_precedence, lookup_user_infix_assoc, own_loop_labels, register_loop_label,
    register_op_prec, register_op_precedence, register_user_infix_assoc, register_user_sub,
    register_user_test_assertion_sub, reset_user_subs, resolve_op_precedence,
    restore_declare_keywords, set_eval_language_version_preseed,
};
pub use slang_hooks::{
    NameSite, extend_slang_name, parse_slang_arglist, parse_slang_for_expr,
    parse_slang_pointy_block, parse_slang_shim_production, parse_slang_signature,
    parse_slang_statementlist, parse_slang_trait, parse_slang_variable, pointy_starter,
    run_slang_action, run_slang_action_at, slang_action_activator, slang_action_rule,
    slang_hook_rule, slang_host_wrapped_rule, slang_identifier_end, slang_lexeme_rule,
    slang_methodop_takes_spaced_args, slang_overrides_action, slang_wrapper_rule,
    statement_action_keyword,
};
pub(in crate::parser) use slang_hooks::{
    hooks_snapshot, note_slang_activation, numish_hook, register_action, register_hook,
    register_wrapper, restore_hooks, set_activator, set_host as set_slang_host,
    sigilless_variable_len, slang_reads_terms, statement_control_hook, statementlist_wrapper,
    take_wrapper_back_call, term_hook, trait_mod_hook,
};
pub use slang_lang::{COMP_LANG_CLASS, LANG_ACTIVATIONS_ATTR, SlangUseSpec, set_slang_preseed};
pub(in crate::parser) use slang_lang::{apply_slang_preseed, comp_lang_value};
pub(in crate::parser) use slang_modes::{restore_slang_modes, slang_modes_snapshot};
pub(in crate::parser) use slang_multiness::multi_declarator_hook;
pub use slang_multiness::{Multiness, take_slang_multiness};
pub use slang_use::apply_slang_overrides;
pub(in crate::parser) use slang_use::maybe_activate_slang_use;
pub(in crate::parser) use slang_wrapper_block::announce_routine_body;
pub(in crate::parser) use user_ops::has_unknown_imports;
pub use user_ops::{DeclaredNameKind, declared_name_kind};
pub(in crate::parser) use user_ops::{
    binds_term_name, is_circumfix_close_delimiter, is_circumfix_close_delimiter_word,
    is_declared_symbol_name, is_user_declared_postfix_sub, is_user_declared_prefix_sub,
    is_user_defined_infix, match_user_declared_circumfix_op, match_user_declared_infix_symbol_op,
    match_user_declared_postcircumfix_op, match_user_declared_postfix_op,
    match_user_declared_prefix_op, match_user_declared_term_symbol, names_a_run_time_term,
    note_run_time_term, register_sigilless_variable, register_user_callable_term_symbol,
    register_user_sigiled_value_term, register_user_term_symbol, scope_own_routine_names,
};
pub use user_ops::{is_statement_prefix_word, is_user_declared_value_term};

/// A single lexical scope frame tracking both user-declared subs and module imports.
#[derive(Clone)]
enum TermBinding {
    Value(String),
    Callable(String),
}

#[derive(Clone, Default)]
pub(in crate::parser) struct LexicalScope {
    user_subs: HashSet<String>,
    /// The `our` routines known by their package-qualified name
    /// (`qualified_routines.rs`); only the outermost scope holds any.
    qualified_routines: HashSet<String>,
    /// The statement-level variable declarations of this scope, by sigiled
    /// name, with the start offset of the statement (`outer_vars`).
    declared_vars: HashMap<String, u32>,
    /// The variables and parameters a parse-time `BEGIN` may reach here
    /// (ADR-18342 amendment 1, `begin_scope_vars`).
    begin_scope_vars: begin_scope_vars::BeginScopeVars,
    /// The slang hooks as they were before a `use` in this scope activated a
    /// slang: the activation ends with the scope, so leaving it restores them.
    slang_hooks_before_use: Option<slang_hooks::SlangHooks>,
    /// The package declarators (`event`, EEL) a slang activated in this scope
    /// added: like the slang's hooks they end with the scope.
    slang_declarators: Vec<String>,
    /// Declaration text of the plain named subs of this scope (`use Slang &sub`, #17055).
    sub_sources: HashMap<String, String>,
    prefix_operator_subs: HashSet<String>,
    postfix_operator_subs: HashSet<String>,
    infix_operator_subs: HashSet<String>,
    circumfix_operator_subs: HashSet<String>,
    postcircumfix_operator_subs: HashSet<String>,
    infix_assoc: HashMap<String, String>,
    test_assertion_subs: HashSet<String>,
    imported_functions: HashSet<String>,
    /// An import into this scope provides `trait_mod` candidates the program
    /// runs (Test's `trait_mod:<is>` is native: `is test-assertion` is no
    /// candidate a variable trait's family joins).
    foreign_trait_mods: bool,
    term_symbols: HashMap<String, TermBinding>,
    /// Those of `term_symbols` that hold a container or a value known only at
    /// run time: a sigilless variable or parameter, a constant of a `$x`.
    run_time_terms: HashSet<String>,
    /// Compile-time constants (name → string value) for resolving `<<$x>>` in operator names.
    compile_time_constants: HashMap<String, String>,
    /// Term constants whose initializer is an operator's code reference
    /// (`constant T = &infix:<*>`): name → that spelling, which a precedence
    /// trait naming the constant (`is tighter(T)`) reads where no loader
    /// runs it, as in a module's export scan (#21549).
    operator_constants: HashMap<String, String>,
    /// Constants with an integer value (`constant N = 3`): name → value, which
    /// the colon pair of an extended name (`sub a:x(N * 2)`) may compute with.
    int_constants: HashMap<String, i64>,
    /// A constant whose value the parse does not know is declared here.
    computed_constant: bool,
    /// Term constants whose value is a literal, by name.
    literal_constants: HashMap<String, crate::ast::Literal>,
    /// Constants whose value is a list of colon pairs (`constant TAGS =
    /// |(:a, :b)`): name → the pair keys, for an `is export(TAGS)` trait.
    export_tag_constants: HashMap<String, Vec<String>>,
    /// Constants whose initializer is a static word list (`constant @l =
    /// <a b>`, `constant L = 'a'..'c'`): the name as an enum body spells it
    /// (`@l`, `L`) → the words, which a computed enum body naming the
    /// constant reads without running it (#22121).
    static_list_constants: HashMap<String, Vec<String>>,
    /// Operator precedence levels. Key is full operator name (e.g. `infix:<add>`),
    /// value is numeric precedence level.
    op_precedence: HashMap<String, i32>,
    /// A user operator's `Routine.prec` hash, keyed like `op_precedence`.
    op_prec: HashMap<String, crate::op_prec::OpPrec>,
    /// User-declared class/role/grammar/enum names. Used to disambiguate
    /// identifiers like `S` from the `S///` substitution operator.
    user_types: HashSet<String>,
    /// Those of them that take no type argument: classes, grammars, enums and
    /// subsets.
    unparametric_types: HashSet<String>,
    /// The type names a `use` in this scope imports.
    used_types: HashSet<String>,
    /// The type names an `EVAL`'s calling unit declares, shared rather than
    /// copied into `user_types` (ADR-22586 D2). Only the unit's root scope
    /// holds them; read them through [`Self::has_user_type`] /
    /// [`Self::user_type_names`].
    caller_types: Option<std::sync::Arc<CallerTypes>>,
    /// The *values* of user-declared enums (`enum E <FOO BAR>` → `FOO`, `BAR`),
    /// including those of an enum a `use`d module exports. An enum value is by
    /// construction a complete nullary term, never the head of a listop call,
    /// which is what the `?? then !!` guard needs to know — the user-declared
    /// twin of `builtin_enum_consts::is_variant`.
    user_enum_values: HashSet<String>,
    /// The subset of `user_enum_values` a `use` brought in (see
    /// `module_exports/enum_values.rs`).
    imported_enum_values: HashSet<String>,
    /// The name text (the `Str`) of each enum value whose declaration spells
    /// its value literally (`enum E (A => "a")` → `a`, `enum F <X Y>` → `Y`),
    /// for an extended name's `:sym(A)` colon pair (#20670). An imported
    /// value's text travels with the module scan.
    enum_value_texts: HashMap<String, String>,
    /// User-declared enum type names, including enum types harvested from a
    /// `use`d module. This keeps the `when` matcher gobble check precise for a
    /// qualified member such as `ConvRule::RuleType::julian-day`: the head is
    /// an enum type, not merely an arbitrary package-qualified class name.
    user_enum_types: HashSet<String>,
    /// Sigilless value terms a `use`d module declares (`constant SQLT_NUM is
    /// export = 2;`, `my \foo = ...`), harvested from the module scan. Like an
    /// enum value these are complete nullary terms, so a bareword naming one is
    /// not an undeclared name — which is all the `when`-matcher gobbled-block
    /// check needs to know. Deliberately kept out of `term_symbols`: that table
    /// steers real parse decisions (`match_user_declared_term_symbol`), and this
    /// set only feeds a diagnostic. So does a term of the unit's own that is
    /// spelled like a keyword (`my \loop = 3`).
    imported_value_terms: HashSet<String>,
    /// The subset of `imported_value_terms` that holds a type object.
    imported_type_constants: HashSet<String>,
    /// Set once this compunit has `use`d a module whose exports are computed by
    /// a run-time `sub EXPORT` hook. Such a hook can install ANY name into the
    /// importer's scope -- including the CORE term keywords `True`/`False`/
    /// `Nil`/`Empty`/`Any`, which `keyword_literal` otherwise folds straight to
    /// an `Expr::Literal` at parse time and no run-time import could ever
    /// shadow (#9047). The names it installs are generally not statically
    /// knowable (Logic::Ternary computes them from the `use` arguments), so the
    /// parser cannot know *which* keyword is shadowed -- only that one might
    /// be. That is enough: in such a compunit the five keywords compile to
    /// `Expr::ShadowableTermKeyword`, which resolves the name against the
    /// import at run time and falls back to the keyword's constant value.
    /// Everywhere else the constant folding is untouched.
    imports_export_hook_module: bool,
    /// Set once a `use` in this scope named a module whose source the parse
    /// cannot find: any name may be one of its exports (#24891).
    imports_unknown_module: bool,
    /// `no worries` lexical pragma: when true, compiler "Potential difficulties"
    /// warnings (e.g. the empty-`<>` colonpair warning) are suppressed in this
    /// scope and any nested scopes (inherited via `push_scope`).
    worries_suppressed: bool,
    /// `use experimental :cached` lexical pragma: `is cached` is refused with
    /// `X::Experimental` unless this is set in the scope or one enclosing it
    /// (inherited via `push_scope`).
    experimental_cached: bool,
    /// `use experimental :will-complain`: `will complain` is refused unless
    /// this is set in the scope or one enclosing it.
    experimental_will_complain: bool,
    /// `use trace` lexical pragma: while true, every statement parsed in this
    /// scope (and the scopes nested in it) gets a `Stmt::Trace` hook ahead of
    /// it. Inherited via `push_scope`; `no trace` clears it for the rest of the
    /// scope. See `parser::stmt::trace`.
    trace_pragma: bool,
    /// `use fatal` is in effect: a worry of the parse is an error. Inherited via
    /// `push_scope`.
    fatal_pragma: bool,
    /// `use attributes :D/:U/:_` smiley for unsmileyed attribute types; empty
    /// when no pragma is active. Lexical: a nested scope inherits it and its
    /// own `use attributes` ends with the block.
    attributes_pragma: String,
    /// The same for `use variables :D/:U/:_` and unsmileyed variable types.
    variables_pragma: String,
    /// `use nqp` is in effect.
    nqp_pragma: bool,
    /// `use MONKEY-TYPING` is in effect.
    monkey_typing_pragma: bool,
    /// `use isms` (or `use isms <Perl5>`) is in effect: `say;` and `lc;` are calls.
    perl5_isms: bool,
    /// The type captures (`::T`) of the routine this scope is the body of.
    /// Not inherited.
    type_captures: Vec<String>,
    /// The lexical expansion of a backslash-n escape in a quoted string.
    quoted_newline: Option<&'static str>,
    /// Whether this scope is the body of a NAMED routine declaration
    /// (`sub`/`method`/`submethod`, incl. `multi`/`proto`, and the anonymous
    /// `sub (...) {...}` / `method {...}` forms — which clone like routines).
    /// NOT inherited by nested scopes (reset in `push_scope`); set by
    /// `mark_current_scope_routine_body`. Drives the mint-time classification
    /// of anonymous state variables — see `anon_state_is_per_call`.
    is_routine_body: bool,
    /// Loop labels declared in this scope (`MY-LABEL: for ... { }`). A Raku loop
    /// label is an ordinary identifier — hyphens and lowercase included — so
    /// `next`/`last`/`redo` cannot recognise its argument by shape alone. The
    /// label always appears textually before the loop body that references it,
    /// so recording it at the declaration site is enough for the reference site
    /// to resolve it. See `is_declared_loop_label`.
    /// Each declared loop label and its `Label` object (none with no runtime).
    loop_labels: HashMap<String, Option<crate::ast::HostValue>>,
    /// Names of the anonymous state variables (`$++` / `++$`) minted DIRECTLY in
    /// this scope. When the block finishes parsing, each becomes an implicit
    /// `state` declaration at the top of its statement list — Raku's bare `$` is
    /// a `state` variable of its enclosing block, so this gives it the real
    /// `state` machinery's per-clone identity. NOT inherited by nested scopes
    /// (reset in `push_scope`). See `record_anon_state_name`.
    anon_states: Vec<String>,
    /// Whether `self` is available in this scope: true inside a
    /// method/submethod body and anything lexically nested in it (a plain
    /// `sub`, an `if`/`for`/... block, ...), UNLIKE `is_routine_body` this IS
    /// inherited by nested scopes via `push_scope`'s clone — a `sub` closes
    /// over the enclosing method's `self` transitively. A nested
    /// class/role/grammar/package body clears it explicitly (see
    /// `clear_current_scope_self_available`), since that is a fresh package
    /// with no `self` of its own. Drives whether `reject_attr_params_in_sub`
    /// rejects an attributive parameter (`$!x`) on a plain `sub`.
    self_available: bool,
}

#[derive(Clone, serde::Serialize, serde::Deserialize)]
struct InlineModuleExport {
    name: String,
    precedence: Option<i32>,
    associativity: Option<String>,
    /// True when the exported sub is declared `is test-assertion`. The importer
    /// must re-register it so calls to it in the using file get the caller-line
    /// marker attached at parse time (matching Rakudo's caller-line reporting for
    /// assertion helpers like Test::Assuming's `is-primed-sig`).
    is_test_assertion: bool,
}

pub(in crate::parser) type InlineModuleExportSpec =
    (String, Option<(String, String)>, Option<String>);

thread_local! {
    /// Lexical scope stack. Each `{ }` block pushes a new scope.
    /// `sub` declarations and `use` imports register names into the current (innermost) scope.
    /// Lookups search from innermost to outermost.
    static SCOPES: RefCell<Vec<LexicalScope>> = RefCell::new(vec![LexicalScope::default()]);

    /// Enclosing package path while a package-like declarator's body is parsed.
    /// `package X::Foo { class Missing { } }` pushes `X::Foo` for the duration of
    /// the body, so the nested `class` can also register its composed name
    /// `X::Foo::Missing` as a known type. Raku installs nested declarations under
    /// the composed name, so the parser must recognise that spelling too.
    static PACKAGE_PATH: RefCell<Vec<PackageLevel>> = const { RefCell::new(Vec::new()) };
    /// The package the unit's `unit module` / `unit class` declaration names
    /// (`pragma_preseed::note_unit_package`).
    static UNIT_PACKAGE: RefCell<Option<String>> = const { RefCell::new(None) };
    /// What that declaration, or a `unit role`, makes of the rest of the
    /// unit: the body of a `unit module` / `unit package` is the unit's own
    /// top level, the body of a `unit class` / `role` / `grammar` runs as the
    /// type's body (#21466).
    static UNIT_PACKAGE_BODY: RefCell<Option<PackageBody>> = const { RefCell::new(None) };
    /// Whether the unit being parsed has declared a package-like type (a
    /// `class`/`role`/`grammar`/`module`/`package` block) yet; a `unit`
    /// declarator after one is too late (`pragma_preseed::note_package_declared`).
    static PACKAGE_DECLARED: RefCell<bool> = const { RefCell::new(false) };

    /// Library search paths set before parsing, mirroring the runtime's lib_paths.
    static LIB_PATHS: RefCell<lib_paths::ParserLibPaths> =
        const { RefCell::new(lib_paths::ParserLibPaths::new()) };

    /// `-M` modules awaiting the mainline parse (see `set_parser_preload_modules`).
    static PRELOAD_MODULES: RefCell<Vec<String>> = const { RefCell::new(Vec::new()) };

    /// Tracks which modules are currently being scanned to avoid infinite recursion.
    static LOADING_MODULES: RefCell<HashSet<String>> = RefCell::new(HashSet::new());

    /// Program file path, used to find modules relative to the script.
    static PROGRAM_PATH: RefCell<Option<String>> = const { RefCell::new(None) };

    /// The file the compilation unit currently being parsed was read from —
    /// what `$?FILE` folds to. Unlike `PROGRAM_PATH` (always the script), this
    /// tracks the module being parsed while `load_module` recurses, so a sub in
    /// a module reports the module's own path. `None` leaves `$?FILE` as a
    /// runtime lookup (EVAL and other synthesized parses).
    static SOURCE_FILE: RefCell<Option<String>> = const { RefCell::new(None) };
    /// Whether the compilation unit being parsed is a module (`use`/`need`/
    /// `require`) rather than the program or an `EVAL`. See
    /// `set_parser_module_unit`.
    static MODULE_UNIT: RefCell<bool> = const { RefCell::new(false) };

    /// Operator sub names to pre-register after scope reset (for EVAL).
    static EVAL_OPERATOR_PRESEED: RefCell<Vec<String>> = const { RefCell::new(Vec::new()) };
    /// The associativities and precedences of the operators around an `EVAL`,
    /// to register after scope reset.
    static EVAL_CALLER_OPERATORS: RefCell<CallerOperators> =
        RefCell::new(CallerOperators::default());
    /// User-declared sub names to pre-register after scope reset (for EVAL).
    /// These are subs defined in the outer runtime scope that EVAL'd code
    /// should see as declared (so e.g. `first.uc` can parse as
    /// `first().uc` when a user sub `first` shadows the `first` listop).
    static EVAL_USER_SUB_PRESEED: RefCell<Vec<String>> = const { RefCell::new(Vec::new()) };
    /// Type names (class/role/enum/subset/grammar) the calling unit has
    /// declared, re-registered after `reset_user_subs` so an EVAL'd snippet
    /// parses them as declared types rather than undeclared barewords.
    static EVAL_USER_TYPE_PRESEED: RefCell<Option<std::sync::Arc<CallerTypes>>> =
        const { RefCell::new(None) };
    /// Sigilless *value* term names (a `constant Foo = 1`, a `my \\x`) the
    /// calling unit has declared, re-registered after `reset_user_subs` for the
    /// same reason as the type preseed above: without them an EVAL'd snippet
    /// sees every outer constant as an undeclared bareword, which the `when`
    /// gobbled-block check reports as a syntax error on valid code.
    static EVAL_USER_VALUE_TERM_PRESEED: RefCell<Vec<String>> = const { RefCell::new(Vec::new()) };
    static CURRENT_LANGUAGE_VERSION: RefCell<String> = RefCell::new("6.d".to_string());
    /// Declarator keywords registered by a `use`d module's EXPORTHOW::DECLARE
    /// (`my package EXPORTHOW { package DECLARE { constant kw = SomeHOW } }`)
    /// or by a slang's `token package_declarator:sym<kw>` (ADR-0091):
    /// keyword → what it declares. Unit-scoped: cleared on parser reset and
    /// saved/restored around nested module scans.
    static DECLARE_KEYWORDS: RefCell<HashMap<String, DeclareKeyword>> =
        RefCell::new(HashMap::new());
    /// Language version the EVAL'd unit starts at, instead of the 6.d default.
    /// EVAL inherits the caller's language revision in rakudo (`use v6.e.PREVIEW;
    /// EVAL 'sprintf("%#x", -256)'` yields `-0x100`), and a `use vX` inside the
    /// EVAL'd string still overrides it.
    static EVAL_LANGUAGE_VERSION_PRESEED: RefCell<Option<String>> = const { RefCell::new(None) };
    /// Inline module exports: module name → list of exported sub names.
    /// Populated when parsing `module Foo { sub bar() is export { ... } }` blocks.
    /// Used by `import` to register exported operators at parse time.
    static INLINE_MODULE_EXPORTS: RefCell<HashMap<String, Vec<InlineModuleExport>>> =
        RefCell::new(HashMap::new());
    /// Whether the unit being parsed has, before the parse position, a
    /// compile-time effect mutsu still performs after the parse: a `BEGIN`
    /// phaser that did not run at parse time, a `proto`, or a `multi` the
    /// parse could not stamp with its installation order (candidates rank by
    /// it; `sub::install_order`). Until those happen at parse time too
    /// (ADR-17558 §7.1), a `use` after one is left to the BEGIN-time prologue,
    /// so the module does not run ahead of what was written before it.
    static UNIT_BEGIN_SEEN: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Whether a scope inside the unit's top level, open at the parse position,
/// binds a constant or a sigilless term: a method of a package the parse
/// composes there would not see it (#20166).
// Cost: O(s), s = open scopes.
pub(in crate::parser) fn nested_scope_binds_terms() -> bool {
    SCOPES.with(|scopes| {
        scopes
            .borrow()
            .iter()
            .skip(1)
            .any(|scope| !scope.compile_time_constants.is_empty() || !scope.term_symbols.is_empty())
    })
}

/// Whether a scope inside the unit's top level, open at the parse position,
/// declares an operator routine (`multi sub infix:<->(...)`): a method of a
/// package the parse composes there would use the core operator (#20885).
// Cost: O(s * r), s = open scopes, r = routines they declare.
pub(in crate::parser) fn nested_scope_declares_operator() -> bool {
    SCOPES.with(|scopes| {
        scopes.borrow().iter().skip(1).any(|scope| {
            scope
                .begin_scope_vars
                .multis
                .iter()
                .map(|(name, _)| name)
                .chain(scope.begin_scope_vars.subs.iter().map(|(name, _)| name))
                .any(|name| crate::parser::stmt::sub::is_operator_routine_name(name))
        })
    })
}

/// Whether the parse position is inside a block of the unit rather than at
/// its top level.
// Cost: O(1).
pub(in crate::parser) fn in_nested_scope() -> bool {
    SCOPES.with(|scopes| scopes.borrow().len() > 1)
}

/// How deep the innermost open scope is nested in the unit (0 at its top
/// level).
// Cost: O(1).
pub(in crate::parser) fn scope_depth() -> usize {
    SCOPES.with(|scopes| scopes.borrow().len().saturating_sub(1))
}

/// Note that the unit being parsed has a compile-time effect here (a `BEGIN`
/// phaser, a `multi` or `proto` declaration).
// Cost: O(1).
pub(in crate::parser) fn note_unit_compile_time_effect() {
    UNIT_BEGIN_SEEN.with(|seen| seen.set(true));
    begin_at_parse::UNIT_PROLOGUE_EFFECT_SEEN.with(|seen| seen.set(true));
}

/// Note that the unit has, here, a compile-time effect a later `use` must
/// not overtake (ADR-17558 §7.6), which no closed `BEGIN` after it can
/// observe: a candidate of a nested scope, lexical to it, which a `BEGIN`
/// reaches only by its name (ADR-20414).
// Cost: O(1).
pub(in crate::parser) fn note_unit_use_order_effect() {
    UNIT_BEGIN_SEEN.with(|seen| seen.set(true));
}

/// Note that the unit has, here, an effect the BEGIN-time prologue still
/// performs, which a later closed `BEGIN` must not overtake (ADR-17558
/// §7.12), without holding back a later `use` (§7.6).
// Cost: O(1).
pub(in crate::parser) fn note_unit_prologue_effect() {
    begin_at_parse::UNIT_PROLOGUE_EFFECT_SEEN.with(|seen| seen.set(true));
}

/// Whether a compile-time effect of the unit precedes the parse position.
// Cost: O(1).
pub(in crate::parser) fn unit_compile_time_effect_seen() -> bool {
    UNIT_BEGIN_SEEN.with(std::cell::Cell::get)
}

/// Save the lexical parser scopes around a nested fragment parse. The nested
/// parser starts a fresh compilation unit and therefore resets this stack; the
/// caller must restore it before continuing the enclosing source parse.
pub(in crate::parser) fn snapshot_scopes() -> Vec<LexicalScope> {
    SCOPES.with(|scopes| scopes.borrow().clone())
}

/// Take the scope stack, leaving a fresh one.
// Cost: O(1).
pub(in crate::parser) fn take_scopes() -> Vec<LexicalScope> {
    SCOPES.with(|scopes| scopes.replace(vec![LexicalScope::default()]))
}

pub(in crate::parser) fn restore_scopes(scopes: Vec<LexicalScope>) {
    SCOPES.with(|current| *current.borrow_mut() = scopes);
}

/// What kind of package a body belongs to.
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum PackageBody {
    Class,
    Role,
    Grammar,
    Module,
    Package,
}

impl PackageBody {
    /// Whether the package takes the methods declared in it.
    // Cost: O(1).
    pub(in crate::parser) fn is_type(self) -> bool {
        matches!(self, Self::Class | Self::Role | Self::Grammar)
    }

    /// The declarator.
    // Cost: O(1).
    pub(in crate::parser) fn declarator(self) -> &'static str {
        match self {
            Self::Class => "class",
            Self::Role => "role",
            Self::Grammar => "grammar",
            Self::Module => "module",
            Self::Package => "package",
        }
    }
}

/// A package-like declarator whose body is being parsed.
#[derive(Clone)]
pub struct PackageLevel {
    name: String,
    body: PackageBody,
}

// Cost: O(d), d = enclosing package depth.
fn level_names(path: &[PackageLevel]) -> Vec<String> {
    path.iter().map(|level| level.name.clone()).collect()
}

/// The kind of the innermost package around the parse position; `None` in the
/// mainline.
// Cost: O(1), plus the length of the innermost role's name.
pub(in crate::parser) fn innermost_package_body() -> Option<PackageBody> {
    if in_unnamed_package_body() {
        return Some(PackageBody::Class);
    }
    PACKAGE_PATH.with(|path| {
        let path = path.borrow();
        match (innermost_role_body(), path.last()) {
            (Some((_, depth)), _) if depth >= path.len() => Some(PackageBody::Role),
            (_, Some(level)) => Some(level.body),
            (_, None) => UNIT_PACKAGE_BODY.with(|body| *body.borrow()),
        }
    })
}

pub(in crate::parser) fn snapshot_package_path() -> Vec<PackageLevel> {
    PACKAGE_PATH.with(|path| path.borrow().clone())
}

/// The names the packages whose bodies are being parsed go by there, innermost
/// first, each with its full name: its own short name and its full name. Its
/// stub type object exists while its body is parsed, as rakudo's `$*PACKAGE`
/// does, so a parse-time `BEGIN` or constant in the body can name it (#20595).
// Cost: O(d²), d = enclosing package depth.
pub(in crate::parser) fn parsing_packages() -> Vec<(String, String)> {
    PACKAGE_PATH.with(|path| {
        let path = level_names(&path.borrow());
        let mut names = Vec::with_capacity(path.len() * 2);
        for depth in (0..path.len()).rev() {
            let full = path[..=depth].join("::");
            if path[depth] != full {
                names.push((path[depth].clone(), full.clone()));
            }
            names.push((full.clone(), full));
        }
        names
    })
}

/// The full name of the innermost package-like body around the parse
/// position, a role's included: what `$?PACKAGE` names there (#20998). A
/// type declared in a role body is named under the role.
// Cost: O(d), d = enclosing package depth.
pub(in crate::parser) fn parsing_package_scope() -> Option<String> {
    PACKAGE_PATH.with(|path| {
        let path = level_names(&path.borrow());
        match innermost_role_body() {
            Some((role, depth)) if depth >= path.len() => Some(role),
            Some((role, depth)) => Some(format!("{role}::{}", path[depth..].join("::"))),
            None => (!path.is_empty()).then(|| path.join("::")),
        }
    })
}

/// The full name a role declared here as `name` goes by, and the depth of
/// the package path its body opens at.
// Cost: O(d), d = enclosing package depth.
pub(in crate::parser) fn role_full_name(name: &str) -> (String, usize) {
    let name = name.strip_prefix("GLOBAL::").unwrap_or(name);
    let depth = PACKAGE_PATH.with(|path| path.borrow().len());
    let full = match parsing_package_scope() {
        Some(scope) => format!("{scope}::{name}"),
        None => name.to_string(),
    };
    (full, depth)
}

pub(in crate::parser) fn restore_package_path(path: Vec<PackageLevel>) {
    PACKAGE_PATH.with(|current| *current.borrow_mut() = path);
}

/// Whether an EVAL is seeding the next `reset_user_subs` with names (or a
/// language revision) from its calling unit.
///
/// A module scan nested inside such a parse sees those seeded names, so its
/// result is not a pure function of the module sources — which is exactly what
/// the on-disk scan cache ([`crate::scan_cache`]) keys on. The cache steps
/// aside while any preseed is live rather than risk storing, or serving, a
/// result that belongs to one particular EVAL.
pub fn eval_preseed_active() -> bool {
    EVAL_OPERATOR_PRESEED.with(|p| !p.borrow().is_empty())
        || EVAL_CALLER_OPERATORS.with(|p| !p.borrow().is_empty())
        || EVAL_USER_SUB_PRESEED.with(|p| !p.borrow().is_empty())
        || EVAL_USER_TYPE_PRESEED.with(|p| p.borrow().is_some())
        || EVAL_USER_VALUE_TERM_PRESEED.with(|p| !p.borrow().is_empty())
        || EVAL_LANGUAGE_VERSION_PRESEED.with(|p| p.borrow().is_some())
}

/// Numeric precedence levels of the infix operators, one per level of the
/// built-in ones. Higher values bind tighter; the space between two levels is
/// for the operators declared `is looser` or `is tighter` than one of them
/// (`relative_precedence`).
///
/// `or` `xor` `orelse`, and `and` `andthen` `notandthen`: looser than every
/// list infix. An operator declared at or around these levels is read by the
/// word-logical chain, up to [`PREC_LOOSEST_WORD`].
pub(in crate::parser) const PREC_WORD_OR: i32 = -20_000;
pub(in crate::parser) const PREC_WORD_AND: i32 = -10_000;
/// The tightest level of the word-logical chain; the list infixes start above.
pub(in crate::parser) const PREC_LOOSEST_WORD: i32 = -5_000;
pub const PREC_SEQUENCE: i32 = 1_000;
/// The comma operator: one step tighter than the list-infix level and looser
/// than `||`. It is only a reference level for `is looser<,>` / `is
/// tighter<,>` / `is equiv<,>` — the comma itself is parsed by the list layer,
/// not by the precedence climb. An operator declared `is looser<,>` lands at or
/// below this level and so takes a whole comma list as its operand.
pub const PREC_COMMA: i32 = 2_000;
/// Item assignment and `=>`.
pub(in crate::parser) const PREC_ITEM_ASSIGNMENT: i32 = 3_000;
/// `not` `so`.
pub(in crate::parser) const PREC_LOOSE_UNARY: i32 = 2_500;
/// `?? !!` `ff`.
pub(in crate::parser) const PREC_CONDITIONAL: i32 = 4_000;
/// `||` `^^` `//` `min` `max`.
pub(in crate::parser) const PREC_OR_OR: i32 = 5_000;
pub(in crate::parser) const PREC_AND_AND: i32 = 6_000;
/// `==` `eq` `~~` `before` `(elem)`: the comparisons that chain.
pub(in crate::parser) const PREC_CHAINING: i32 = 7_000;
/// `..` `but` `cmp` `<=>`: the non-associative infixes.
pub(in crate::parser) const PREC_STRUCTURAL: i32 = 8_000;
/// `|` `^` `(|)` `(-)`.
pub(in crate::parser) const PREC_JUNCTIVE_OR: i32 = 9_000;
/// `&` `(&)` `(.)`.
pub(in crate::parser) const PREC_JUNCTIVE_AND: i32 = 10_000;
pub(in crate::parser) const PREC_CONCAT: i32 = 11_000;
/// `x` / `xx`: looser than the additive level, tighter than concatenation.
pub(in crate::parser) const PREC_REPLICATION: i32 = 12_000;
pub(in crate::parser) const PREC_ADDITIVE: i32 = 13_000;
/// The level of an infix declared `is equiv(&f)` of a routine that is no
/// operator, read where a trait-less infix is: using it is an error.
pub(in crate::parser) const PREC_MISSING: i32 = PREC_ADDITIVE - 1;
pub(in crate::parser) const PREC_MULTIPLICATIVE: i32 = 14_000;
/// The tightest an infix declared `is tighter(&infix:<*>)` can get by further
/// steps. From here to [`PREC_POWER`] the levels are those just looser than
/// `**`, which are tighter than a symbolic prefix.
pub(in crate::parser) const PREC_TIGHTER_THAN_MULTIPLICATIVE: i32 = 15_000;
pub(in crate::parser) const PREC_POWER: i32 = 16_000;
/// `++` and the postfixes, for an infix declared next to one.
pub(in crate::parser) const PREC_TIGHTER_THAN_POWER: i32 = 16_500;
pub(in crate::parser) const PREC_PREFIX: i32 = 17_000;

impl LexicalScope {
    /// Whether this scope binds the type `name`, its own or its `EVAL`
    /// caller's.
    // Cost: O(k), k = length of `name`.
    pub(in crate::parser) fn has_user_type(&self, name: &str) -> bool {
        self.user_types.contains(name)
            || self.caller_types.as_ref().is_some_and(|t| t.contains(name))
    }

    /// Every type name this scope binds, its own and its `EVAL` caller's.
    // Cost: O(1) to build; O(n) to walk, n = names.
    pub(in crate::parser) fn user_type_names(&self) -> impl Iterator<Item = &String> {
        self.user_types
            .iter()
            .chain(self.caller_types.iter().flat_map(|t| t.iter()))
    }

    /// Create a nested frame that inherits lexical modes but owns no bindings.
    /// The scope stack itself provides visibility into the parent frames.
    fn nested(parent: &Self) -> Self {
        Self {
            imports_export_hook_module: parent.imports_export_hook_module,
            imports_unknown_module: false,
            worries_suppressed: parent.worries_suppressed,
            experimental_cached: parent.experimental_cached,
            experimental_will_complain: parent.experimental_will_complain,
            trace_pragma: parent.trace_pragma,
            fatal_pragma: parent.fatal_pragma,
            attributes_pragma: parent.attributes_pragma.clone(),
            variables_pragma: parent.variables_pragma.clone(),
            nqp_pragma: parent.nqp_pragma,
            monkey_typing_pragma: parent.monkey_typing_pragma,
            perl5_isms: parent.perl5_isms,
            quoted_newline: parent.quoted_newline,
            self_available: parent.self_available,
            ..Self::default()
        }
    }

    /// Every routine, type and term name this scope binds.
    // Cost: O(1) to build; O(n) to walk, n = names the scope binds.
    fn bound_names(&self) -> impl Iterator<Item = &String> {
        self.user_subs
            .iter()
            .chain(&self.imported_functions)
            .chain(&self.user_types)
            .chain(&self.user_enum_values)
            .chain(&self.imported_value_terms)
            .chain(self.term_symbols.keys())
            .chain(self.compile_time_constants.keys())
    }

    /// Hand every name this scope binds to the CORE type fold
    /// (`parser::core_type_fold`, ADR-0115), which must not fold a name the
    /// unit binds anywhere.
    fn note_bound_names(&self) {
        use crate::parser::core_type_fold::{note_bound, note_bound_among};
        self.bound_names().for_each(|n| note_bound(n));
        if let Some(caller) = &self.caller_types {
            note_bound_among(caller);
        }
    }
}

/// The routine, type and term names the scopes inside the unit's top level
/// bind at the parse position: a nested `BEGIN` of the program that names one
/// means that scope's, not the unit's top-level routine or package
/// (ADR-20414).
// Cost: O(n), n = names the enclosing inner scopes bind.
pub(in crate::parser) fn inner_scope_symbols() -> Vec<String> {
    SCOPES.with(|scopes| {
        scopes
            .borrow()
            .iter()
            .skip(1)
            .flat_map(LexicalScope::bound_names)
            .cloned()
            .collect()
    })
}

/// Hand the names of every scope still open to the CORE type fold, and turn
/// the fold off for a unit whose imports the parse cannot see in full: one
/// that imported through a `sub EXPORT` hook, or `use`d a module no scan
/// could resolve (a `use lib` computed at run time, a `require`). Called once,
/// when the unit has parsed and before the fold runs.
pub fn settle_core_type_fold() {
    SCOPES.with(|s| s.borrow().iter().for_each(LexicalScope::note_bound_names));
    if term_keywords_shadowable() || !type_index_is_complete() {
        crate::parser::core_type_fold::disable_unit();
    }
}

/// This module's per-unit thread-locals, for [`crate::parser::unit_state::suspend`].
// Cost: O(1).
pub(in crate::parser) fn suspend_unit_state(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    unit.take(&SCOPES, vec![LexicalScope::default()]);
    unit.take(&PACKAGE_PATH, Vec::new());
    unit.take(&UNIT_PACKAGE, None);
    unit.take(&UNIT_PACKAGE_BODY, None);
    unit.take(&PACKAGE_DECLARED, false);
    unit.take(&LIB_PATHS, lib_paths::ParserLibPaths::new());
    unit.take(&PRELOAD_MODULES, Vec::new());
    unit.take(&PROGRAM_PATH, None);
    unit.take(&SOURCE_FILE, None);
    unit.take(&MODULE_UNIT, false);
    unit.take(&EVAL_OPERATOR_PRESEED, Vec::new());
    unit.take(&EVAL_CALLER_OPERATORS, CallerOperators::default());
    unit.take(&EVAL_USER_SUB_PRESEED, Vec::new());
    unit.take(&EVAL_USER_TYPE_PRESEED, None);
    unit.take(&EVAL_USER_VALUE_TERM_PRESEED, Vec::new());
    unit.take(&EVAL_LANGUAGE_VERSION_PRESEED, None);
    unit.take(&CURRENT_LANGUAGE_VERSION, "6.d".to_string());
    unit.take(&DECLARE_KEYWORDS, HashMap::new());
    unit.take_cell(&UNIT_BEGIN_SEEN, false);
    unit.take_cell(&begin_at_parse::UNIT_PROLOGUE_EFFECT_SEEN, false);
    // A slang action that runs between a statement's nested `BEGIN` and the
    // statement's note (ADR-21813) must not consume what that `BEGIN` left.
    unit.take_cell(&begin_at_parse::REPLAY_RETURNED, false);
    unit.take_cell(&begin_at_parse::NESTED_REPLAY_RETURNED, false);
    begin_at_parse::suspend_unit_declarations(unit);
    unit.take(&begin_at_parse::BLOCK_FRAGMENT_BEGINS, Vec::new());
    unit.take(&compose_at_parse::UNIT_PACKAGE_DECLS, Default::default());
    unit.take(&compose_at_parse::UNIT_COMPOSED_ROLES, Default::default());
    unit.take(&compose_at_parse::UNIT_COMPOSE_OUTCOMES, Default::default());
    registry::suspend_unit_state(unit);
    l10n::suspend_unit_state(unit);
    slang_lang::suspend_unit_state(unit);
    slang_wrapper_block::suspend_unit_state(unit);
    slang_modes::suspend_unit_state(unit);
    slang_multiness::suspend_unit_state(unit);
    slang_hooks::suspend_unit_state(unit);
    module_exports::suspend_unit_state(unit);
}

#[cfg(test)]
mod tests {
    use super::module_exports::extract_exported_names;
    use super::{say_stmt, statement};
    use crate::ast::{Expr, Stmt};

    #[test]
    fn extract_exported_names_fallback_handles_proto_and_kebab_case_names() {
        let source = r#"
proto sub is_run(|) is export {*}
sub get_out(Str $code, :@compiler-args) is export { }
proto doesn't-hang(|) is export {*}
sub helper() { }
"#;
        let exports = extract_exported_names(source);
        let names: Vec<String> = exports.iter().map(|e| e.name.clone()).collect();
        assert!(names.contains(&"is_run".to_string()));
        assert!(names.contains(&"get_out".to_string()));
        assert!(names.contains(&"doesn't-hang".to_string()));
        assert!(!names.contains(&"helper".to_string()));
    }

    #[test]
    fn say_stmt_rejects_adjacent_statement_keyword_without_separator() {
        let err = say_stmt("say and die 73266").unwrap_err();
        assert!(
            err.messages
                .iter()
                .any(|msg| msg.contains("Confused. Two terms in a row"))
        );
    }

    #[test]
    fn statement_does_not_fall_back_after_invalid_say_args() {
        assert!(statement("say and die 73266").is_err());
    }

    #[test]
    fn statement_rewrites_scalar_decl_before_cross_metaop() {
        let (_, stmt) = statement("my $a = (1, 3) X (2, 4);").unwrap();
        match stmt {
            Stmt::Expr(Expr::MetaOp { meta, left, .. }) => {
                assert_eq!(meta, "X");
                match left.as_ref() {
                    Expr::DoStmt(inner) => match inner.as_ref() {
                        Stmt::VarDecl { name, expr, .. } => {
                            assert_eq!(name, "a");
                            assert!(
                                matches!(expr.peel_parens(), Expr::ArrayLiteral(items) if items.len() == 2)
                            );
                        }
                        other => panic!("expected VarDecl in DoStmt, got {other:?}"),
                    },
                    other => panic!("expected DoStmt on left side, got {other:?}"),
                }
            }
            other => panic!("expected rewritten X meta-op statement, got {other:?}"),
        }
    }

    #[test]
    fn statement_keeps_array_meta_assign_as_assignment() {
        let (_, stmt) = statement("@a [X+]= @b;").unwrap();
        let stmt = crate::parser::test_lower::stmt(stmt);
        match stmt {
            Stmt::Assign { name, expr, .. } => {
                assert_eq!(name, "@a");
                match expr {
                    Expr::MetaOp {
                        meta,
                        op,
                        left,
                        right,
                    } => {
                        assert_eq!(meta, "X");
                        assert_eq!(op, "+");
                        assert!(matches!(left.as_ref(), Expr::ArrayVar(name) if name == "a"));
                        assert!(matches!(right.as_ref(), Expr::ArrayVar(name) if name == "b"));
                    }
                    other => panic!("expected meta-op rhs, got {other:?}"),
                }
            }
            other => panic!("expected array assignment statement, got {other:?}"),
        }
    }
}
