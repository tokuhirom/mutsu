//! The parse-time side of slang activation (ADR-0026 §2.1).
//!
//! `use_stmt` calls [`maybe_activate_slang_use`] after the ordinary module
//! scan. When the used module activates a slang — its source directly `use`s
//! Slangify, or it calls `$*LANG.define_slang` from its own no-argument
//! `sub EXPORT` (ADR-0091) — the module is executed at parse time in a fresh
//! interpreter on a fresh thread (`runtime::slang_activation`), its
//! `$*LANG.define_slang` registrations are mapped onto parser mode flags and
//! package declarator keywords, and the rest of the current compilation unit
//! parses in the changed mode. Slang state is lexically scoped to the
//! unit: `reset_user_subs` clears it at parse start, and nested module scans
//! snapshot/restore it.

use super::*;

/// Whether a `routine-declarator:sym<sub>` token body spells a keyword other
/// than the stock `<.routine-sub>` and reads the definition with `key-origin`.
// Cost: O(n), n = body length.
fn respells_sub_keyword(body: &str) -> bool {
    let Some(at) = body.find("key-origin(") else {
        return false;
    };
    // The keyword group is what precedes the definition (`<routine-def=.`).
    let head = body[..at]
        .rsplit_once('<')
        .map_or(&body[..at], |(head, _)| head);
    let keywords: String = head
        .replace(":ratchet", "")
        .replace(":sigspace", "")
        .replace("<.end-keyword>?", "")
        .replace("<.end-keyword>", "")
        .split_whitespace()
        .collect();
    !keywords.is_empty() && keywords != "<.routine-sub>"
}

/// Apply one slang registration's overrides to the current unit's parser
/// state: production overrides become [`SlangModes`] flags, and `L10N::XX`
/// vocabulary tokens / `<category>2ast` mappings become the unit's
/// [`L10nVocabulary`].
///
/// An override that is neither is a hard error naming the rule (ADR-0026
/// §2.2): silently ignoring it would leave the unit parsing under a grammar
/// the slang meant to change. Production overrides are tried first — Tuxic's
/// `routine-declarator:sym<sub>` would otherwise look like an L10N `routine-`
/// token.
pub(crate) fn apply_slang_overrides(
    overrides: &[crate::runtime::slang_activation::SlangRuleOverride],
) -> Result<(), String> {
    let mut modes = slang_modes();
    let mut vocabulary = l10n_vocabulary_snapshot()
        .map(|v| (*v).clone())
        .unwrap_or_default();
    for over in overrides {
        // A re-statement of the stock `sub` declarator (Tuxic's, whose only
        // keyword is `<.routine-sub>`) is a no-op mode; one that spells keywords
        // of its own and reads the core definition after them with `key-origin`
        // (Slang::Mosdef's `lambda` / `λ`) is a production the host runs.
        if matches!(
            over.name.as_str(),
            "routine-declarator:sym<sub>" | "routine_declarator:sym<sub>"
        ) && over.body.as_deref().is_some_and(respells_sub_keyword)
        {
            register_hook(&over.name, over.body.as_deref());
            continue;
        }
        if apply_slang_rule_override(&mut modes, &over.name).is_some() {
            continue;
        }
        if !over.aliases.is_empty() {
            let aliases = over
                .aliases
                .iter()
                .map(|(localized, canonical)| (localized.as_str(), canonical.as_str()));
            if over.name.ends_with("2str") {
                vocabulary.insert_position_aliases(&over.name, aliases);
            } else {
                vocabulary.insert_aliases(aliases);
            }
            continue;
        }
        if vocabulary.try_insert_token(&over.name, over.body.as_deref()) {
            continue;
        }
        // The names a bare `my NAME` may declare (Slang::Nogil / Slang::Emoji).
        if over.name == "sigilless-variable"
            && let Some(body) = over.body.as_deref()
            && (body.contains("<.ident>") || body.contains(":So>"))
        {
            modes.sigilless_ident |= body.contains("<.ident>");
            modes.sigilless_symbol |= body.contains(":So>");
            continue;
        }
        // The lexemes that open a pointy block (Slang::Lambda's `λ`).
        if over.name == "pointy-block-starter"
            && let Some(starters) = over.body.as_deref().and_then(parse_pointy_starters)
        {
            register_pointy_starters(starters);
            continue;
        }
        // A new production of a hookable category (ADR-15762): the slang host
        // runs its token and action where the parser reaches it.
        // A core action the slang overrides (ADR-15762 slice 3): the
        // expressions the parse builds go through it before the unit is finalized.
        // (A `statement-control` keyword the slang also writes a token for is a
        // production of its own, handled below.)
        if slang_action_rule(&over.name)
            && !(statement_action_keyword(&over.name).is_some() && over.body.is_some())
        {
            register_action(&over.name);
            continue;
        }
        // A core production the slang wraps with a method of its name
        // (ADR-16888): the parser asks the host where it parses the production.
        if slang_wrapper_rule(&over.name) && over.body.is_none() {
            register_wrapper(&over.name);
            continue;
        }
        // A core production only the slang's own tokens call: the host runs the
        // override when one does, the parser has nothing to register.
        if slang_host_wrapped_rule(&over.name) && over.body.is_none() {
            continue;
        }
        // Its token must be written by the slang: an actions-only method names
        // a production nothing declares, which stays an error.
        if slang_hook_rule(&over.name).is_some()
            && overrides
                .iter()
                .any(|o| o.name == over.name && o.body.is_some())
        {
            if over.body.is_some() {
                register_hook(&over.name, over.body.as_deref());
            }
            continue;
        }
        // A helper token of the slang's own productions (`eel-marker`, called as
        // `<.eel-marker>` from another token it defines): it runs on the slang host
        // when that token does, so the parser has nothing to register. A new rule
        // nothing of the slang's refers to is still refused, as is a `:sym<...>`
        // production of a category the parser does not hook.
        // A rule the core grammar lacks is the slang's own whatever its body (embedded
        // code makes the body something other than one regex literal).
        if !over.name.contains(':')
            && over.aliases.is_empty()
            && ((over.body.is_some() && is_helper_of_other_rule(&over.name, overrides))
                || !is_core_grammar_rule(&over.name))
        {
            continue;
        }
        // A candidate of a proto category the slang declares itself
        // (Polyglot::Brainfuck's `BF-command:sym<+>` under its own
        // `proto token BF-command`): like a helper token, only the slang's own
        // tokens reach it, so the parser has nothing to register.
        if let Some((category, _)) = over.name.split_once(":sym")
            && !category.is_empty()
            && !is_core_grammar_rule(category)
            && (overrides.iter().any(|o| o.name == category)
                || is_helper_of_other_rule(category, overrides))
        {
            continue;
        }
        return Err(format!(
            "Slang activation NYI: grammar rule override '{}' is not supported by this \
             implementation (recognized: {}, and the L10N vocabulary token categories)",
            over.name,
            RECOGNIZED_PRODUCTION_OVERRIDES.join(", ")
        ));
    }
    let vocabulary = (!vocabulary.is_empty()).then(|| std::rc::Rc::new(vocabulary));
    let changed = modes != slang_modes() || vocabulary != l10n_vocabulary_snapshot();
    if changed {
        set_slang_modes(modes);
        set_l10n_vocabulary(vocabulary);
        // A memoized parse from before the grammar changed must not be
        // replayed under the new one.
        crate::parser::invalidate_all_memos();
    }
    Ok(())
}

/// Activate slang parser modes for the rest of the current unit if `module`
/// is slang-activating. Returns an error message when activation itself
/// fails (module load error, or an override of a grammar rule mutsu does not
/// support) — the `use` statement must then fail to parse, never silently
/// continue in the wrong grammar.
///
/// On success, returns the routine names the module exports to this `use`
/// (`import_tags`, as for [`super::register_loaded_use_exports`]), now
/// registered in the current scope: a slang module does not load at parse
/// time in the program interpreter yet, so its activation is what tells the
/// parse which routines and operators the `use` imports (#18091).
pub(in crate::parser) fn maybe_activate_slang_use(
    module: &str,
    arg: Option<&Expr>,
    import_tags: Option<&[String]>,
) -> Result<Vec<String>, String> {
    if !super::module_exports::module_activates_slang(module) {
        return Ok(Vec::new());
    }
    let exports = activate_slang_module(
        module,
        arg.and_then(literal_use_args),
        import_tags.map(<[String]>::to_vec),
    )?;
    Ok(super::compile_consts::register_activation_exports(exports))
}

/// Activate the slang of `module`, which is known to have one, with the
/// `use` arguments already read: [`maybe_activate_slang_use`]'s work, and how
/// a unit parse seeded with an earlier unit's language (`$?LANG`,
/// `slang_lang`) activates that language's slangs again.
///
/// Returns the routines the module exports to `import_tags` (see
/// [`crate::runtime::slang_activation::SlangActivation::exports`]).
pub(in crate::parser) fn activate_slang_module(
    module: &str,
    use_args: Option<Vec<SlangUseArg>>,
    import_tags: Option<Vec<String>>,
) -> Result<Vec<crate::compile_time_loader::LoadedExport>, String> {
    // Activation executes the module; a non-executing parse (`--dump-ast`,
    // the analysis API) stays in the ordinary grammar instead (#11212).
    if crate::parser::no_execute::no_execute() {
        return Ok(Vec::new());
    }
    // An export scan of a module the program's parse-time loader then loads
    // only predicts what the module provides: the module's own compile
    // activates its slangs in process, and the load reads its exports from
    // the loaded unit, so the prediction does not start an activation
    // interpreter for them (ADR-17558 §7.10).
    if super::module_exports::in_export_scan_before_parse_time_load() {
        return Ok(Vec::new());
    }
    // No recursive activation: the activation sub-interpreter's own parses
    // (the slang module chain) must not spawn further activation threads.
    if std::thread::current().name()
        == Some(crate::runtime::slang_activation::ACTIVATION_THREAD_NAME)
    {
        return Ok(Vec::new());
    }
    // The interpreter compiling this unit loaded the module when the parser
    // reached its `use` and recorded the slang it registered (ADR-17558
    // slice 4); its exports reached the parse as the loaded unit's. A slang
    // it did not activate (no loader, a `use` it does not take, or a slang
    // whose productions need a host) activates in the activation interpreter.
    //
    // The re-parse of a unit that builds its `$*CU` runs no slang: it applies
    // the activation the unit's own parse applied, whose host answers what
    // that parse was answered (`crate::slang_replay`).
    let buffer = crate::parser::primary::parsing_buffer();
    let activation = if let Some(replayed) =
        crate::slang_replay::replayed_activation(module, use_args.as_deref(), buffer)
    {
        replayed.map_err(|e| format!("slang activation for '{module}' failed: {e}"))?
    } else if let Some(activation) =
        crate::compile_time_loader::slang_activation(module, use_args.as_deref())
    {
        // The loaded unit supplies the exports of an in-process activation.
        let loaded = crate::compile_time_loader::loaded_facts(module, import_tags.as_deref())
            .map(|facts| facts.exports)
            .unwrap_or_default();
        crate::slang_replay::record_activation(module, use_args.as_deref(), &activation, loaded);
        activation
    } else {
        let activation = crate::runtime::slang_activation::run_slang_activation(
            module.to_string(),
            parser_lib_paths(),
            use_args.clone(),
            import_tags,
        )
        .map_err(|e| format!("slang activation for '{module}' failed: {e}"))?;
        crate::slang_replay::record_activation(
            module,
            use_args.as_deref(),
            &activation,
            Vec::new(),
        );
        activation
    };
    // The language from here on includes this slang (`$?LANG`, `slang_lang`);
    // the activation ends with the enclosing block like its hooks do.
    note_slang_activation_scope();
    note_slang_activation(module, use_args);
    // Package declarators the slang added (ADR-0091): each keyword parses
    // like `class`/`role` for the rest of the enclosing block, with the declarator's
    // metaclass attached at registration time.
    //
    // A keyword an outer scope already has stays with that scope: only one
    // this `use` introduces ends with the current block.
    for decl in &activation.declarators {
        let introduced = !super::registry::is_declare_keyword(&decl.keyword);
        register_declare_keyword(module, &decl.keyword, decl.is_role());
        if introduced && super::registry::is_declare_keyword(&decl.keyword) {
            super::compile_consts::note_slang_declarator(&decl.keyword);
        }
    }
    for keyword in &activation.supersede_keywords {
        register_scoped_supersede_keyword(module, keyword);
    }
    if !activation.declarators.is_empty() || !activation.supersede_keywords.is_empty() {
        // A memoized parse from before the keyword existed must not be
        // replayed now that it is a declarator.
        crate::parser::invalidate_all_memos();
    }
    if let Some(host) = activation.host {
        note_slang_activation_scope();
        set_slang_host(host);
        set_activator(module);
    }
    // `define_slang` already validated these on the activation thread; this
    // only re-reports if the two maps ever drift apart.
    apply_slang_overrides(&activation.rules)
        .map_err(|e| format!("slang activation for '{module}': {e}"))?;
    Ok(activation.exports)
}

/// The literal arguments of a `use` statement (`use Foo 'a', 42`), in the form
/// the activation thread carries them. `None` when any argument is not a plain
/// string/number/boolean literal or a `&sub` of the unit: such a `use` activates with no arguments, as
/// it did before arguments were passed at all.
pub(super) use crate::runtime::slang_activation::{SlangRuleOverride, SlangUseArg};

fn literal_use_args(arg: &Expr) -> Option<Vec<SlangUseArg>> {
    let items: &[Expr] = match arg.peel_parens() {
        Expr::ArrayLiteral(items) => items,
        single => std::slice::from_ref(single),
    };
    items
        .iter()
        .map(|item| match item.peel_parens() {
            Expr::Literal(v) => SlangUseArg::from_literal(v),
            // A routine of the unit being parsed (`use overload::constant &integer`):
            // the slang host rebuilds it from the declaration's text (#17055).
            Expr::CodeVar(name) => unit_sub_source(name).map(|source| SlangUseArg::Routine {
                name: name.clone(),
                source,
            }),
            _ => None,
        })
        .collect()
}

/// Whether `name` is a rule of rakudo's own main grammar (without a `:sym<>`
/// adverb). A colon-free rule a slang declares that is not one is its own helper:
/// a method of the slang's grammar role calls it (`self.eel-body`), which is
/// not visible from the rule bodies.
// Cost: O(log n), n = core rules.
fn is_core_grammar_rule(name: &str) -> bool {
    static RULES: std::sync::OnceLock<Vec<&'static str>> = std::sync::OnceLock::new();
    RULES
        .get_or_init(|| {
            include_str!("core_grammar_rules.txt")
                .lines()
                .filter(|l| !l.is_empty() && !l.starts_with('#'))
                .collect()
        })
        .binary_search(&name)
        .is_ok()
}

/// Whether another rule of `overrides` calls the rule `name` as a subrule
/// (`<name>`, `<.name>`, `<name=...>` and `$<x>=<name>` all contain `name>` or
/// `name=` right after an opening `<`, optionally with a leading `.` or `?`/`!`).
// Cost: O(r * n), r = overrides, n = size of a rule body.
fn is_helper_of_other_rule(name: &str, overrides: &[SlangRuleOverride]) -> bool {
    let calls = [
        format!("<{name}>"),
        format!("<.{name}>"),
        format!("<?{name}>"),
        format!("<!{name}>"),
        format!("<{name} "),
        format!("<.{name} "),
        format!("<{name}("),
        format!("<.{name}("),
        format!("=<{name}>"),
    ];
    overrides.iter().any(|other| {
        other.name != name
            && other
                .body
                .as_deref()
                .is_some_and(|body| calls.iter().any(|call| body.contains(call.as_str())))
    })
}

#[cfg(test)]
mod respell_tests {
    use super::respells_sub_keyword;

    #[test]
    fn tuxic_shape_is_the_stock_keyword() {
        let tuxic = "\n        <.routine-sub>\n        <.end-keyword>?\n        <routine-def=.key-origin('routine-def', 'sub')>\n    ";
        assert!(!respells_sub_keyword(tuxic));
    }

    #[test]
    fn tuxic_body_as_the_activation_reads_it() {
        // The adverb of a `token` is part of the body text.
        let tuxic = ":ratchet <.routine-sub>\n        <.end-keyword>?\n        <routine-def=.key-origin('routine-def', 'sub')>\n    ";
        assert!(!respells_sub_keyword(tuxic));
    }

    #[test]
    fn mosdef_shape_respells_the_keyword() {
        let mosdef = "\n        [ <.routine-sub> | lambda | 'λ' ]\n        <.end-keyword>\n        <routine-def=.key-origin('routine-def', 'sub')>\n    ";
        assert!(respells_sub_keyword(mosdef));
    }

    #[test]
    fn a_body_without_key_origin_is_not_a_respelling() {
        assert!(!respells_sub_keyword("'sub' <.end-keyword> <routine-def>"));
    }
}

#[cfg(test)]
mod core_rule_tests {
    use super::is_core_grammar_rule;

    #[test]
    fn snapshot_is_sorted_for_binary_search() {
        let rules: Vec<&str> = include_str!("core_grammar_rules.txt")
            .lines()
            .filter(|l| !l.is_empty() && !l.starts_with('#'))
            .collect();
        assert!(rules.windows(2).all(|w| w[0] < w[1]));
    }

    #[test]
    fn knows_rules_rakudo_2026_11_added() {
        for rule in [
            "claim-leading-doc",
            "enter-package-body",
            "leave-package-header",
            "vet-c-style-for",
        ] {
            assert!(is_core_grammar_rule(rule), "{rule}");
        }
        assert!(is_core_grammar_rule("statementlist"));
        assert!(!is_core_grammar_rule("eel-body"));
    }
}
