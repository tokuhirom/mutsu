use super::*;

/// Register a user-declared sub name so it can be recognized as a call without parens.
pub fn register_user_sub(name: &str) {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let current = scopes
            .last_mut()
            .expect("scope stack should never be empty");
        let name = name.to_string();
        if current.user_subs.insert(name.clone()) {
            if name.starts_with("prefix:<") && name.ends_with('>') {
                crate::parser::expr::USER_PREFIX_STARTS
                    .note(&name["prefix:<".len()..name.len() - 1]);
                current.prefix_operator_subs.insert(name);
            } else if name.starts_with("postfix:<") && name.ends_with('>') {
                crate::parser::expr::USER_POSTFIX_STARTS
                    .note(&name["postfix:<".len()..name.len() - 1]);
                current.postfix_operator_subs.insert(name);
            } else if name.starts_with("infix:<") && name.ends_with('>') {
                crate::parser::expr::note_user_infix_symbol(&name["infix:<".len()..name.len() - 1]);
                current.infix_operator_subs.insert(name);
            } else if name.starts_with("circumfix:<") && name.ends_with('>') {
                current.circumfix_operator_subs.insert(name);
            } else if name.starts_with("postcircumfix:<") && name.ends_with('>') {
                crate::parser::expr::USER_POSTFIX_STARTS
                    .note(&name["postcircumfix:<".len()..name.len() - 1]);
                current.postcircumfix_operator_subs.insert(name);
            }
        }
    });
    // Circumfix/postcircumfix subs change how expressions parse, so invalidate memos.
    if name.starts_with("circumfix:") || name.starts_with("postcircumfix:") {
        crate::parser::invalidate_all_memos();
    }
}

/// Record a loop label declaration (`MY-LABEL: for ... { }`) so that a later
/// `next`/`last`/`redo MY-LABEL` in the loop body recognises its argument.
///
/// A Raku loop label is an ordinary identifier: `MY-LABEL`, `my-label` and
/// `Outer` are all legal, and there is no shape that distinguishes one from any
/// other bareword. The label is always written before the body that references
/// it, so the declaration is already registered by the time the reference is
/// parsed. Registered in the *current* scope; the loop body pushes a nested
/// scope, and `is_declared_loop_label` searches outwards.
///
/// `at` is the source at the label's name; the `Label` value the bareword
/// evaluates to in term position (`FOO.next`, `f(FOO)`) is built here, once,
/// from the name, the unit's file, the line and the source around `at`.
pub fn register_loop_label(name: &str, at: &str) {
    let file = crate::unit_source_file::current()
        .map(|f| f.resolve())
        .unwrap_or_else(|| "<unknown>".to_string());
    let line = crate::parser::primary::current_line_number(at);
    let prematch = crate::parser::primary::source_chars_before(at, 20);
    let postmatch: String = at
        .get(name.len()..)
        .unwrap_or("")
        .chars()
        .take(20)
        .collect();
    let label = crate::parse_hooks::make_label(&crate::parse_hooks::LabelSite {
        name,
        file: &file,
        line,
        prematch: &prematch,
        postmatch: &postmatch,
    });
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let current = scopes
            .last_mut()
            .expect("scope stack should never be empty");
        current.loop_labels.insert(name.to_string(), label);
    });
    // `next FOO` parses differently once `FOO` is a known label, so a memoized
    // parse of the body taken before the declaration must not be reused.
    crate::parser::invalidate_all_memos();
}

/// Whether `name` was declared as a loop label in any enclosing scope.
pub fn is_declared_loop_label(name: &str) -> bool {
    SCOPES.with(|s| {
        s.borrow()
            .iter()
            .rev()
            .any(|scope| scope.loop_labels.contains_key(name))
    })
}

/// The `Label` value of the innermost declared loop label named `name`.
pub fn declared_loop_label_value(name: &str) -> Option<crate::ast::HostValue> {
    SCOPES.with(|s| {
        s.borrow()
            .iter()
            .rev()
            .find_map(|scope| scope.loop_labels.get(name).cloned().flatten())
    })
}

pub fn register_user_infix_assoc(name: &str, assoc: &str) {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let current = scopes
            .last_mut()
            .expect("scope stack should never be empty");
        current
            .infix_assoc
            .insert(name.to_string(), assoc.to_string());
    });
}

/// Resolve a reference operator to its numeric precedence level.
pub fn resolve_op_precedence(ref_op: &str) -> Option<i32> {
    // Strip &-sigil if present: &infix:<+> -> infix:<+>
    let op = ref_op.strip_prefix('&').unwrap_or(ref_op);

    // Reduction form: &[+] -> +
    if let Some(symbol) = op.strip_prefix('[').and_then(|s| s.strip_suffix(']')) {
        return resolve_infix_symbol_precedence(symbol);
    }

    // Full categorical name: infix:<+>, prefix:<foo>, etc.
    if let Some(symbol) = op.strip_prefix("infix:<").and_then(|s| s.strip_suffix('>')) {
        return resolve_infix_symbol_precedence(symbol);
    }
    // The interpolating spelling, needed when the symbol holds a `>`
    // (`is tighter(&infix:«|>»)`).
    if let Some(symbol) = op
        .strip_prefix("infix:\u{ab}")
        .and_then(|s| s.strip_suffix('\u{bb}'))
    {
        return resolve_infix_symbol_precedence(symbol);
    }
    if op.starts_with("prefix:<") || op.starts_with("postfix:<") {
        // A user-defined prefix/postfix may itself carry a precedence trait, and a later
        // `is looser(&postfix:<k>)` has to be relative to *that* level, not to the default
        // one it would have had without the trait.
        return Some(lookup_op_precedence(op).unwrap_or(PREC_PREFIX));
    }

    // Bare symbol: +, *, **, ~
    resolve_infix_symbol_precedence(op)
}

/// The level of an operator declared `is RELATION(...)` of one at `level`:
/// `tighter` lands between it and the next tighter built-in level, `looser`
/// between it and the next looser one.
// Cost: O(1).
pub fn relative_precedence(relation: &str, level: i32) -> i32 {
    // `~`, `x` and `+` are only five apart, so each side of a gap needs its
    // own place in it, looser than what the other side of the gap declares.
    let (tighter, looser) = match level {
        PREC_STRUCTURAL => (3, 5),
        PREC_CONCAT => (2, 3),
        PREC_REPLICATION => (2, 2),
        PREC_ADDITIVE => (5, 2),
        _ if level > PREC_STRUCTURAL && level < PREC_ADDITIVE => (1, 1),
        // Looser than `**` is still tighter than a symbolic prefix, which is
        // tighter than an infix just above `*`.
        PREC_POWER => (5, 1),
        _ => (5, 5),
    };
    match relation {
        "tighter" => level + tighter,
        "looser" => level - looser,
        _ => level,
    }
}

fn resolve_infix_symbol_precedence(symbol: &str) -> Option<i32> {
    match symbol {
        "+" | "-" => Some(PREC_ADDITIVE),
        "*" | "/" | "%" | "div" | "mod" | "gcd" | "lcm" => Some(PREC_MULTIPLICATIVE),
        "**" => Some(PREC_POWER),
        "~" => Some(PREC_CONCAT),
        // The replication level sits between the additive and concatenation ones.
        "x" | "xx" => Some(PREC_REPLICATION),
        "but" | "does" => Some(PREC_STRUCTURAL),
        "&&" => Some(PREC_AND_AND),
        "||" | "^^" | "//" => Some(PREC_OR_OR),
        "or" | "xor" | "orelse" => Some(PREC_WORD_OR),
        "and" | "andthen" | "notandthen" => Some(PREC_WORD_AND),
        // The list-infix level: looser than the comma operator, so an operator
        // declared `is equiv<Z>` takes a whole comma list as its operand
        // (#9405).
        "Z" | "X" | "..." | "...^" | "\u{2026}" | "\u{2026}^" | "minmax" => Some(PREC_SEQUENCE),
        // The comma operator, so `is looser<,>` reaches the list-infix level
        // and the operator's right operand is the whole comma list (#18094).
        "," => Some(PREC_COMMA),
        _ => {
            // Check if it's a user-defined op with a registered level; a
            // declared one without a precedence trait sits at the additive
            // level (`is tighter(&infix:<mine>)` is relative to that).
            lookup_op_precedence(&format!("infix:<{}>", symbol)).or_else(|| {
                crate::parser::stmt::simple::is_user_defined_infix(symbol).then_some(PREC_ADDITIVE)
            })
        }
    }
}

thread_local! {
    /// Whether an operator as loose as `and` was ever declared. The
    /// word-logical chain looks for one only then.
    static WORD_LEVEL_INFIX: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// The declared infix at the start of `input` that is as loose as `and` or
/// `or`: its level and length.
// Cost: O(1) until such an operator is declared; then O(s), s = enclosing
// parser scopes, when `input` opens with an infix.
pub fn declared_word_level_infix(input: &str) -> Option<(i32, usize)> {
    if !WORD_LEVEL_INFIX.with(std::cell::Cell::get) {
        return None;
    }
    let (name, len) = crate::parser::expr::parse_custom_infix_word_pub(input)?;
    let level = lookup_custom_infix_precedence(&name)?;
    (level <= PREC_LOOSEST_WORD).then_some((level, len))
}

/// Register a numeric precedence level for an operator.
pub fn register_op_precedence(name: &str, level: i32) {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let current = scopes
            .last_mut()
            .expect("scope stack should never be empty");
        current.op_precedence.insert(name.to_string(), level);
    });
    if level <= PREC_LOOSEST_WORD {
        WORD_LEVEL_INFIX.with(|seen| seen.set(true));
    }
}

/// Record a user operator's `Routine.prec` hash for the rest of the scope.
pub fn register_op_prec(name: &str, prec: crate::op_prec::OpPrec) {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let current = scopes
            .last_mut()
            .expect("scope stack should never be empty");
        current.op_prec.insert(name.to_string(), prec);
    });
}

/// The `Routine.prec` hash the innermost user declaration of the operator
/// `name` in scope declared with a trait, if any did.
// Cost: O(d), d = lexical scope depth.
pub fn lookup_op_prec(name: &str) -> Option<crate::op_prec::OpPrec> {
    SCOPES.with(|s| {
        s.borrow()
            .iter()
            .rev()
            .find_map(|scope| scope.op_prec.get(name).cloned())
    })
}

/// Look up the numeric precedence level for an operator.
pub fn lookup_op_precedence(name: &str) -> Option<i32> {
    SCOPES.with(|s| {
        let scopes = s.borrow();
        for scope in scopes.iter().rev() {
            if let Some(v) = scope.op_precedence.get(name) {
                return Some(*v);
            }
        }
        None
    })
}

/// Look up the precedence level for a custom infix word operator by its bare name.
pub fn lookup_custom_infix_precedence(symbol: &str) -> Option<i32> {
    lookup_op_precedence(&format!("infix:<{}>", symbol))
}

/// Look up the precedence level for a custom prefix operator by its full name.
pub fn lookup_prefix_precedence(full_name: &str) -> Option<i32> {
    lookup_op_precedence(full_name)
}

/// Look up the precedence level for a custom postfix operator by its full name.
pub fn lookup_postfix_precedence(full_name: &str) -> Option<i32> {
    lookup_op_precedence(full_name)
}

pub fn lookup_user_infix_assoc(symbol: &str) -> Option<String> {
    let key = format!("infix:<{}>", symbol);
    SCOPES.with(|s| {
        let scopes = s.borrow();
        for scope in scopes.iter().rev() {
            if let Some(v) = scope.infix_assoc.get(&key) {
                return Some(v.clone());
            }
        }
        None
    })
}

/// Register a user-declared sub with `is test-assertion`.
pub fn register_user_test_assertion_sub(name: &str) {
    SCOPES.with(|s| {
        let mut scopes = s.borrow_mut();
        let current = scopes
            .last_mut()
            .expect("scope stack should never be empty");
        current.test_assertion_subs.insert(name.to_string());
    });
}

/// Remember the source text of the `sub` declaration `name` in the current scope.
// Cost: O(n), n = length of the declaration's text.
pub fn record_unit_sub_source(name: &str, source: &str) {
    SCOPES.with(|s| {
        if let Some(scope) = s.borrow_mut().last_mut() {
            scope
                .sub_sources
                .insert(name.to_string(), source.to_string());
        }
    });
}

/// The source text of the sub `name` declared before this point in an enclosing
/// scope, if any.
// Cost: O(d + n), d = scope depth, n = length of the declaration's text.
pub fn unit_sub_source(name: &str) -> Option<String> {
    SCOPES.with(|s| {
        s.borrow()
            .iter()
            .rev()
            .find_map(|scope| scope.sub_sources.get(name).cloned())
    })
}

/// Reset all scopes (called at parse start).
pub fn reset_user_subs() {
    SCOPES.with(|s| {
        *s.borrow_mut() = vec![LexicalScope::default()];
    });
    reset_package_path();
    // Each compilation unit gets a fresh type-index completeness verdict: the
    // imports of the unit just parsed say nothing about the next one.
    super::module_exports::take_type_index_incomplete();
    // Apply pre-seeded operator names (for EVAL context)
    EVAL_OPERATOR_PRESEED.with(|preseed| {
        let names = preseed.borrow();
        for name in names.iter() {
            register_user_sub(name);
            register_user_callable_term_symbol(name);
        }
    });
    EVAL_OPERATOR_ASSOC_PRESEED.with(|preseed| {
        let assoc_map = preseed.borrow();
        for (name, assoc) in assoc_map.iter() {
            register_user_infix_assoc(name, assoc);
        }
    });
    EVAL_USER_SUB_PRESEED.with(|preseed| {
        let names = preseed.borrow();
        for name in names.iter() {
            register_user_sub(name);
        }
    });
    EVAL_USER_TYPE_PRESEED.with(|preseed| {
        let names = preseed.borrow().clone();
        SCOPES.with(|s| {
            if let Some(scope) = s.borrow_mut().last_mut() {
                scope.caller_types = names;
            }
        });
    });
    // The constant-term twin of the type preseed: a sigilless `constant Foo`
    // / `my \x` from the calling unit is a complete nullary term, so an EVAL'd
    // snippet must see it as declared rather than as an undeclared bareword.
    EVAL_USER_VALUE_TERM_PRESEED.with(|preseed| {
        let names = preseed.borrow();
        for name in names.iter() {
            super::user_ops::register_user_term_symbol(name);
        }
    });
    CURRENT_LANGUAGE_VERSION.with(|v| {
        // Default to 6.d (rakudo's default for a file with no `use vX` pragma).
        // Version-gated behaviors (subset Nil-reset nominalization, grammar
        // `.parse` Failure, class DESTROY / role BUILD submethod dispatch) thus
        // match rakudo's pragma-less default, which is what roast tests assume.
        *v.borrow_mut() = "6.d".to_string();
    });
    // ... unless this is an EVAL, which inherits the calling unit's revision.
    EVAL_LANGUAGE_VERSION_PRESEED.with(|preseed| {
        if let Some(version) = preseed.borrow().as_deref() {
            set_current_language_version(version);
        }
    });
    DECLARE_KEYWORDS.with(|m| m.borrow_mut().clear());
    // A block nested in the unit (a regex code block's body) is parsed as a
    // fragment that starts from the unit's scopes: it is part of the unit,
    // so it keeps the unit's parse-time `BEGIN` state (#20166).
    if !crate::parser::inherits_enclosing_unit() {
        UNIT_BEGIN_SEEN.with(|seen| seen.set(false));
        begin_at_parse::UNIT_PROLOGUE_EFFECT_SEEN.with(|seen| seen.set(false));
        drop(begin_at_parse::take_parse_time_uses());
        begin_at_parse::BLOCK_FRAGMENT_BEGINS.with(|ran| ran.borrow_mut().clear());
    }
    compose_at_parse::UNIT_PACKAGE_DECLS.with(|decls| decls.borrow_mut().clear());
    compose_at_parse::UNIT_COMPOSED_ROLES.with(|roles| roles.borrow_mut().clear());
    compose_at_parse::UNIT_COMPOSE_OUTCOMES.with(|outcomes| outcomes.borrow_mut().clear());
    EXPORTHOW_ERRORS.with(|e| e.borrow_mut().clear());
    super::slang_modes::reset_slang_modes();
    super::slang_hooks::reset_hooks();
    // ... and, like the language revision above, a nested parse that was asked
    // for a localized slang (`Str.AST("JA")`) re-establishes its vocabulary
    // after the reset rather than losing it to one.
    super::l10n::apply_l10n_preseed();
}

/// Seed the language version an EVAL's nested parse starts at. `None` restores
/// the plain 6.d default used for a fresh compilation unit.
pub fn set_eval_language_version_preseed(version: Option<String>) {
    EVAL_LANGUAGE_VERSION_PRESEED.with(|preseed| {
        *preseed.borrow_mut() = version;
    });
}

pub fn set_current_language_version(version: &str) {
    CURRENT_LANGUAGE_VERSION.with(|v| {
        *v.borrow_mut() = version.to_string();
    });
}

/// What a registered declarator keyword declares. Only the package *kind* is
/// a parse-time concern: which metaclass the declaration is built with is
/// resolved at registration time, from the module's `EXPORTHOW::DECLARE`
/// constant or from the slang's own record (ADR-0091 §2.2).
#[derive(Clone, Debug)]
pub struct DeclareKeyword {
    /// Whether the keyword declares a `role` rather than a `class`. An
    /// EXPORTHOW::DECLARE keyword is always class-like; a slang declarator
    /// says which through its `$*PKGDECL` (ADR-0091).
    pub is_role: bool,
    /// The module whose `EXPORTHOW` registered the entry; a second module
    /// registering the same declarator is an `X::EXPORTHOW::Conflict`.
    pub source: String,
}

/// What an `EXPORTHOW` import got wrong, reported once the unit is parsed.
#[derive(Clone, Debug)]
pub enum ExportHowError {
    /// `X::EXPORTHOW::Conflict`: `directive` is `DECLARE` or `SUPERSEDE`.
    Conflict {
        directive: &'static str,
        declarator: String,
    },
    /// `X::EXPORTHOW::NothingToSupersede`.
    NothingToSupersede { declarator: String },
}

/// Key of the pending [`ExportHowError`] in the declarator table, which gives
/// it the table's unit scoping and nested-scan snapshots.
const EXPORTHOW_ERROR_KEY: &str = "!error";

/// The package declarators the language has before any import.
const BUILTIN_DECLARATORS: [&str; 7] = [
    "class", "role", "grammar", "module", "package", "knowhow", "native",
];

thread_local! {
    static EXPORTHOW_ERRORS: RefCell<HashMap<String, ExportHowError>> =
        RefCell::new(HashMap::new());
}

fn note_exporthow_error(error: ExportHowError) {
    // The first problem of a unit is the one reported.
    EXPORTHOW_ERRORS.with(|e| {
        e.borrow_mut()
            .entry(EXPORTHOW_ERROR_KEY.to_string())
            .or_insert(error);
    });
}

/// The `EXPORTHOW` problem the unit's imports caused, if any (taken once).
pub fn take_exporthow_error() -> Option<ExportHowError> {
    EXPORTHOW_ERRORS.with(|e| e.borrow_mut().remove(EXPORTHOW_ERROR_KEY))
}

/// Register a declarator keyword (from a `use`d module's EXPORTHOW::DECLARE
/// block, or from a slang's `package_declarator:sym<kw>` candidate) for the
/// rest of the compilation unit: `keyword Name { ... }` then parses like
/// `class`/`role` with the declarator's HOW protocol driving registration.
pub fn register_declare_keyword(module: &str, keyword: &str, is_role: bool) {
    DECLARE_KEYWORDS.with(|m| {
        let mut m = m.borrow_mut();
        // A built-in declarator, or one another module imported, cannot be
        // declared again.
        let taken = BUILTIN_DECLARATORS.contains(&keyword)
            || m.get(keyword).is_some_and(|d| d.source != module);
        if taken {
            note_exporthow_error(ExportHowError::Conflict {
                directive: "DECLARE",
                declarator: keyword.to_string(),
            });
            return;
        }
        m.insert(
            keyword.to_string(),
            DeclareKeyword {
                is_role,
                source: module.to_string(),
            },
        );
    });
}

/// The currently registered declarator keywords (the superseded built-in
/// declarators of [`register_supersede_keyword`] are not new keywords).
pub fn declare_keyword_names() -> Vec<String> {
    DECLARE_KEYWORDS.with(|m| {
        m.borrow()
            .keys()
            .filter(|k| !k.starts_with(SUPERSEDE_PREFIX))
            .cloned()
            .collect()
    })
}

/// Table key of a superseded built-in declarator; kept in the declarator table
/// so it shares its unit scoping and nested-scan snapshots.
const SUPERSEDE_PREFIX: &str = "SUPERSEDE::";

/// Record that a `use`d module's `EXPORTHOW::SUPERSEDE` replaces the HOW of the
/// built-in declarator `keyword` (`class`, `role`, ...) for the rest of the unit.
pub fn register_supersede_keyword(module: &str, keyword: &str) {
    DECLARE_KEYWORDS.with(|m| {
        let mut m = m.borrow_mut();
        let key = format!("{SUPERSEDE_PREFIX}{keyword}");
        if !BUILTIN_DECLARATORS.contains(&keyword) && !m.contains_key(keyword) {
            note_exporthow_error(ExportHowError::NothingToSupersede {
                declarator: keyword.to_string(),
            });
            return;
        }
        if m.get(&key).is_some_and(|d| d.source != module) {
            note_exporthow_error(ExportHowError::Conflict {
                directive: "SUPERSEDE",
                declarator: keyword.to_string(),
            });
            return;
        }
        m.insert(
            key,
            DeclareKeyword {
                is_role: keyword == "role",
                source: module.to_string(),
            },
        );
    });
}

/// [`register_supersede_keyword`] for the scope of the `use`: a `SUPERSEDE` the
/// `use` introduces ends with its block, as rakudo's lexical `EXPORTHOW` does
/// (`roast/S12-meta/exporthow.t`, "EXPORTHOW::SUPERSEDE is lexical").
// Cost: O(1).
pub fn register_scoped_supersede_keyword(module: &str, keyword: &str) {
    let key = format!("{SUPERSEDE_PREFIX}{keyword}");
    let introduced = DECLARE_KEYWORDS.with(|m| !m.borrow().contains_key(&key));
    register_supersede_keyword(module, keyword);
    if introduced && DECLARE_KEYWORDS.with(|m| m.borrow().contains_key(&key)) {
        super::compile_consts::note_slang_declarator(&key);
    }
}

/// The declarator keyword a declaration written with the built-in declarator
/// `keyword` records (`PackageMarks::declarator`) when `EXPORTHOW::SUPERSEDE`
/// replaced its HOW.
pub fn superseded_declarator(keyword: &str) -> Option<String> {
    DECLARE_KEYWORDS
        .with(|m| {
            m.borrow()
                .contains_key(&format!("{SUPERSEDE_PREFIX}{keyword}"))
        })
        .then(|| keyword.to_string())
}

/// Does `keyword` declare a role rather than a class?
pub fn declare_keyword_is_role(keyword: &str) -> bool {
    DECLARE_KEYWORDS.with(|m| m.borrow().get(keyword).is_some_and(|d| d.is_role))
}

/// Whether `keyword` is a registered package declarator.
// Cost: O(1).
pub(in crate::parser) fn is_declare_keyword(keyword: &str) -> bool {
    DECLARE_KEYWORDS.with(|m| m.borrow().contains_key(keyword))
}

/// Remove the package declarator `keyword` (its slang's scope ended).
// Cost: O(1).
pub(in crate::parser) fn unregister_declare_keyword(keyword: &str) {
    DECLARE_KEYWORDS.with(|m| {
        m.borrow_mut().remove(keyword);
    });
}

/// Snapshot / restore the DECLARE keyword table around a nested module scan
/// (the nested parse's reset clears it, and any keywords the scanned module
/// itself imports are lexical to that module, not to the importer).
pub(in crate::parser) fn declare_keywords_snapshot() -> DeclareSnapshot {
    DeclareSnapshot(
        DECLARE_KEYWORDS.with(|m| m.borrow().clone()),
        EXPORTHOW_ERRORS.with(|e| e.borrow().clone()),
    )
}

/// The declarator table and the pending `EXPORTHOW` problem, as saved by
/// [`declare_keywords_snapshot`].
pub(in crate::parser) struct DeclareSnapshot(
    HashMap<String, DeclareKeyword>,
    HashMap<String, ExportHowError>,
);

pub(in crate::parser) fn restore_declare_keywords(saved: DeclareSnapshot) {
    DECLARE_KEYWORDS.with(|m| *m.borrow_mut() = saved.0);
    EXPORTHOW_ERRORS.with(|e| *e.borrow_mut() = saved.1);
}

pub fn current_language_version() -> String {
    CURRENT_LANGUAGE_VERSION.with(|v| v.borrow().clone())
}

/// `current_language_version().starts_with(prefix)` without the `String` clone.
///
/// The allocating form is fine at parse time, where it is asked once per
/// construct, but a *VM* hot path cannot pay a heap allocation to ask which
/// language version is in force — `OpCode::MarkLvalueInvocantRefContext` runs on
/// every `$obj.acc.m = v` (ADR-0067's E6 producer), where the clone cost ~29% on
/// a tight loop.
pub fn current_language_version_starts_with(prefix: &str) -> bool {
    CURRENT_LANGUAGE_VERSION.with(|v| v.borrow().starts_with(prefix))
}

/// This module's per-unit thread-locals, for [`crate::parser::unit_state::suspend`].
// Cost: O(1).
pub(in crate::parser) fn suspend_unit_state(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    unit.take(&EXPORTHOW_ERRORS, HashMap::new());
}
