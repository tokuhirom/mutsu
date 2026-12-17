//! The connection between the parser and a slang host (ADR-15762 §2.2): the
//! program interpreter, the parse's compile-time loader, runs a slang's
//! productions through nested calls on the parse's thread (ADR-17558 §2.8).
//! A leaf module -- the parser names it, the runtime's `slang_host` answers.

use crate::ast::HostValue;
use crate::rakuast::Item;

/// Where the statement an action override is offered sits: its end (a
/// character offset of the hook's source; `start` is the hook's own) and the
/// file of its unit (`$*ORIGIN-SOURCE.original-file`).
pub(crate) struct ActionSpan {
    pub(crate) end: usize,
    pub(crate) file: Option<String>,
    /// The parser offers the statement as it commits it (ADR-21813): the
    /// action's `$*R` answers the parser's open scopes.
    pub(crate) parse_scope: bool,
}

/// The core dynamics in force where the host asked for a core production, which
/// the parser's own grammar consults while it parses that production.
#[derive(Clone, Copy, Debug, Default)]
pub(crate) struct BackCallDynamics {
    /// `$*IN_REGEX_ASSERTION`: a `>` ends the expression (rakudo's
    /// `infixstopper`), as in a regex assertion's `<name: args>` arguments.
    pub(crate) in_regex_assertion: bool,
}

/// `Ok(Some((end, node)))`: the production matched up to character offset `end`
/// and built `node`. `Ok(None)`: no match. `Err`: a failure to report.
pub(crate) type HostAnswer = Result<Option<(usize, Item)>, String>;

/// The parser's end of a slang host.
pub(crate) struct SlangHost {
    link: HostLink,
}

/// Where a slang host runs.
enum HostLink {
    /// The program interpreter, the parse's compile-time loader, through
    /// nested calls on this thread (ADR-17558 §2.8, slice 4b), composing the
    /// slang's own grammar and actions roles.
    InProcess {
        grammar_roles: Vec<HostValue>,
        action_roles: Vec<HostValue>,
    },
    /// No host: the re-parse that builds a unit's `$*CU` answers each call
    /// with what the unit's own parse was answered (`crate::slang_replay`).
    Replay,
}

/// One production a slang host runs.
pub(crate) struct HookRequest {
    pub(crate) rule: String,
    pub(crate) source: String,
    pub(crate) start: usize,
    pub(crate) node: Option<Item>,
    pub(crate) block: Option<Item>,
    pub(crate) span: Option<ActionSpan>,
    /// The slang's grammar and actions roles, for a host that serves more than
    /// one slang.
    pub(crate) roles: (Vec<HostValue>, Vec<HostValue>),
    /// The package the production stands in (`GLOBAL` at the top level), for
    /// the resolver of the host: an action binds into the unit's own packages
    /// there (ADR-19903).
    pub(crate) package: Option<String>,
}

/// The parser's answer to a host's back-call for a core production.
pub(crate) type BackCall<'a> = dyn FnMut(&str, usize, BackCallDynamics) -> HostAnswer + 'a;

/// The host on the program interpreter, which loaded the slang module at
/// parse time: its hooks run through the parse's compile-time loader.
// Cost: O(1).
pub(crate) fn in_process(grammar_roles: Vec<HostValue>, action_roles: Vec<HostValue>) -> SlangHost {
    SlangHost {
        link: HostLink::InProcess {
            grammar_roles,
            action_roles,
        },
    }
}

/// The host of a replayed activation, which runs nothing.
// Cost: O(1).
pub(crate) fn replay() -> SlangHost {
    SlangHost {
        link: HostLink::Replay,
    }
}

impl SlangHost {
    /// Run the hook for `rule` on `source`, answering the host's back-calls
    /// through `back_call`.
    // Cost: the slang's own token and action, plus one `back_call` per core
    // rule the token uses.
    /// `unit` is the unit's text and the character offset of `source` in it,
    /// when the parser has them: the host then matches in the whole text, and
    /// the positions it reports are translated back to `source`'s.
    ///
    /// The answer is recorded for the unit's `$*CU` re-parse, which a
    /// [`HostLink::Replay`] host answers from (`crate::slang_replay`).
    pub(crate) fn run_hook(
        &self,
        rule: &str,
        source: &str,
        unit: Option<(&str, usize)>,
        block: Option<Item>,
        back_call: &mut dyn FnMut(&str, usize, BackCallDynamics) -> HostAnswer,
    ) -> HostAnswer {
        let (text, start) = unit.unwrap_or((source, 0));
        use crate::slang_replay::{hook_key, record_answer, recording_target, replayed_answer};
        if matches!(self.link, HostLink::Replay) {
            return replayed_answer(&hook_key(rule, text, start));
        }
        let records = recording_target();
        let answer = self.run_hook_live(rule, text, start, block, back_call);
        if let Some(records) = records {
            record_answer(&records, hook_key(rule, text, start), &answer);
        }
        answer
    }

    // Cost: as [`Self::run_hook`].
    fn run_hook_live(
        &self,
        rule: &str,
        text: &str,
        start: usize,
        block: Option<Item>,
        back_call: &mut dyn FnMut(&str, usize, BackCallDynamics) -> HostAnswer,
    ) -> HostAnswer {
        // The parser sends code-point offsets, the engine's own unit. The host
        // converts the initial offset for its public `subparse(:pos)` call;
        // shim cursor positions remain code points. A finished production's
        // visible `.to` counts graphemes and is converted back here (#17486).
        use crate::grapheme_index::grapheme_to_cp_index;
        let shift = |answer: HostAnswer| {
            answer.map(|found| {
                found.map(|(end, node)| {
                    (grapheme_to_cp_index(text, end).saturating_sub(start), node)
                })
            })
        };
        match &self.link {
            HostLink::Replay => Err("a replay host answers in `run_hook`".to_string()),
            HostLink::InProcess {
                grammar_roles,
                action_roles,
            } => {
                let request = HookRequest {
                    rule: rule.to_string(),
                    source: text.to_string(),
                    start,
                    node: None,
                    block,
                    span: None,
                    roles: (grammar_roles.clone(), action_roles.clone()),
                    package: Some(
                        crate::parser::statement_package_name()
                            .unwrap_or_else(|| "GLOBAL".to_string()),
                    ),
                };
                // A declarator production's action runs with its token here.
                if is_declarator_rule(rule)
                    && let Some(package) = &request.package
                {
                    crate::compile_time_loader::note_declarator_action(package);
                }
                let answer = crate::compile_time_loader::run_slang_hook(
                    request,
                    &mut |rule, pos, dynamics| {
                        back_call(rule, pos.saturating_sub(start), dynamics)
                            .map(|found| found.map(|(end, node)| (end + start, node)))
                    },
                );
                shift(answer)
            }
        }
    }

    /// Run the slang's override of the core action `rule` (`INFIX-EXPR`) over
    /// the `node` the core action built, and answer the node it attached.
    /// `source` is the text the node was parsed from (the `Match`'s `.Str`),
    /// empty when the caller has none.
    // Cost: the slang's own action.
    pub(crate) fn run_action(
        &self,
        rule: &str,
        node: Item,
        source: &str,
    ) -> Result<Item, String> {
        self.run_action_at(rule, node, source, 0, None)
    }

    /// [`Self::run_action`] for a production that occupies `start..` of
    /// `source` (character offsets), as `span` says: a `statement` override's
    /// `Match` is the statement within its unit's text.
    // Cost: the slang's own action, plus O(n) to send `source`.
    pub(crate) fn run_action_at(
        &self,
        rule: &str,
        node: Item,
        source: &str,
        start: usize,
        span: Option<ActionSpan>,
    ) -> Result<Item, String> {
        use crate::slang_replay::{action_key, record_answer, recording_target, replayed_answer};
        let as_answer = |found: &Result<Item, String>| -> HostAnswer {
            found.clone().map(|node| Some((start, node)))
        };
        if matches!(self.link, HostLink::Replay) {
            return match replayed_answer(&action_key(rule, &node, source, start)) {
                Ok(Some((_, node))) => Ok(node),
                Ok(None) => Err(format!("the action override {rule} answered no node")),
                Err(message) => Err(message),
            };
        }
        let records = recording_target();
        let key = records
            .as_ref()
            .map(|_| action_key(rule, &node, source, start));
        let found = self.run_action_live(rule, node, source, start, span);
        if let (Some(records), Some(key)) = (records, key) {
            record_answer(&records, key, &as_answer(&found));
        }
        found
    }

    // Cost: as [`Self::run_action_at`].
    fn run_action_live(
        &self,
        rule: &str,
        node: Item,
        source: &str,
        start: usize,
        span: Option<ActionSpan>,
    ) -> Result<Item, String> {
        match &self.link {
            HostLink::Replay => Err("a replay host answers in `run_action_at`".to_string()),
            HostLink::InProcess {
                grammar_roles,
                action_roles,
            } => {
                let request = HookRequest {
                    rule: rule.to_string(),
                    source: source.to_string(),
                    start,
                    node: Some(node),
                    block: None,
                    span,
                    roles: (grammar_roles.clone(), action_roles.clone()),
                    package: Some(
                        crate::parser::statement_package_name()
                            .unwrap_or_else(|| "GLOBAL".to_string()),
                    ),
                };
                if is_declarator_rule(rule)
                    && let Some(package) = &request.package
                {
                    crate::compile_time_loader::note_declarator_action(package);
                }
                let answer = crate::compile_time_loader::run_slang_hook(request, &mut |_, _, _| {
                    Err(format!(
                        "the action override {rule} asked the parser for a production"
                    ))
                });
                match answer {
                    Ok(Some((_, node))) => Ok(node),
                    Ok(None) => Err(format!("the action override {rule} answered no node")),
                    Err(message) => Err(message),
                }
            }
        }
    }
}

// The facts a slang activation hands the parser (ADR-0026 §2.1, ADR-0091).
// Plain data, kept in this leaf so the parser and the compile-time loader
// (`crate::compile_time_loader`) can carry them without naming the runtime.

/// What one slang activation run learned: the grammar-rule overrides the
/// module's roles declare, and the package declarators they add (ADR-0091).
#[derive(Default)]
pub(crate) struct SlangActivation {
    pub(crate) rules: Vec<SlangRuleOverride>,
    pub(crate) declarators: Vec<SlangDeclarator>,
    /// Built-in declarators whose HOW an `EXPORT` hook replaced through
    /// `LEXICAL::<EXPORTHOW>` (`EXPORTHOW::SUPERSEDE`).
    pub(crate) supersede_keywords: Vec<String>,
    /// The parser's end of the slang host, when a rule is a production hook
    /// (ADR-15762): the program interpreter, which loaded the slang, runs its
    /// tokens and actions.
    pub(crate) host: Option<SlangHost>,
    /// The routines the module exports to the activating `use` (under its
    /// import tags), with their operator precedence, for a replayed
    /// activation (`crate::slang_replay`). Empty for a parse-time load, whose
    /// loaded unit supplies them as for any other `use`.
    pub(crate) exports: Vec<crate::compile_time_loader::LoadedExport>,
}

/// One grammar-rule override a slang role declares: the overridden rule/token
/// name, plus the token's raw regex source when it has one.
///
/// Slang::Tuxic-style slangs override *productions* and the body is Rakudo
/// internals mutsu never executes (ADR-0026 §4), so `body` goes unread. An
/// `L10N::XX` vocabulary role overrides *spellings*, and the body is the
/// localized spelling itself — data, which `parser::stmt::simple::l10n`
/// interprets.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct SlangRuleOverride {
    pub(crate) name: String,
    pub(crate) body: Option<String>,
    /// `localized => canonical` pairs read out of an L10N role's
    /// `<category>2ast` method (`method core2ast { my constant %mapping = ... }`),
    /// which is where the generated roles keep the identifier-position half of
    /// a vocabulary. Empty for every other kind of override.
    pub(crate) aliases: Vec<(String, String)>,
}

/// One package declarator a slang grammar role registered.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct SlangDeclarator {
    /// The keyword itself — the `:sym<...>` of the proto-regex candidate.
    pub(crate) keyword: String,
    /// The `$*PKGDECL` the candidate declares, i.e. which package kind the
    /// keyword builds. `role` makes the keyword a peer of `role`; anything
    /// else (including a kind named after the declarator itself) is built as
    /// a `class`, which is what Rakudo's `package_def` does for every
    /// class-like `$*PKGDECL`.
    pub(crate) kind: String,
    /// Name of the metaclass the declaration is built with, from
    /// `$*LANG.set_how($*PKGDECL, ...)`. Empty when the slang set none, in
    /// which case the keyword is a plain alias for its package kind.
    pub(crate) how_type: String,
}

impl SlangDeclarator {
    pub(crate) fn is_role(&self) -> bool {
        self.kind == "role"
    }
}

/// The class of the language object `$?LANG` / `$*LANG` is.
pub(crate) const COMP_LANG_CLASS: &str = "Raku::Slang::CompLang";
/// The attribute of a language object (and of the grammar handles it gives
/// out) that lists the slang activations in force where `$?LANG` was written,
/// in `value::encode_slang_activations`'s flat form.
pub(crate) const LANG_ACTIVATIONS_ATTR: &str = "activations";

/// One slang activation: the `use`d module and the `use` statement's literal
/// arguments (`None` when it had none).
pub(crate) type SlangUseSpec = (String, Option<Vec<SlangUseArg>>);

/// A literal `use` argument (`use L10N::BG 'no-slangification'`) carried to the
/// activation thread. Plain data rather than a `Value`: the value is built on
/// the activation thread, whose interpreter owns it.
#[derive(Clone, Debug, PartialEq)]
pub(crate) enum SlangUseArg {
    Str(String),
    Int(i64),
    Num(f64),
    Bool(bool),
    /// `&name` of a sub declared earlier in the importing unit, with the text of
    /// its declaration: rebuilt on the host, so the sub must not close over the
    /// unit's other lexicals (#17055).
    Routine {
        name: String,
        source: String,
    },
}

impl SlangUseArg {
    /// The argument for a source literal, or `None` when it is not a plain
    /// string, number or boolean.
    // Cost: O(n), n = length of a string literal.
    pub(crate) fn from_literal(literal: &crate::ast::Literal) -> Option<Self> {
        use crate::ast::LitView;
        Some(match literal.view() {
            LitView::Str(s) => SlangUseArg::Str(s.to_string()),
            LitView::Int(n) => SlangUseArg::Int(n),
            LitView::Num(f) => SlangUseArg::Num(f),
            LitView::Bool(b) => SlangUseArg::Bool(b),
            _ => return None,
        })
    }
}

/// Whether `rule`, a production a slang overrides, is a declarator
/// (`routine-declarator:sym<mold>`, `package-declarator:sym<…>`): its action
/// declares something its enclosing package may observe (ADR-19959 slice 2).
// Cost: O(n), n = length of `rule`.
fn is_declarator_rule(rule: &str) -> bool {
    matches!(
        rule.split(':').next().unwrap_or(rule),
        "routine-declarator" | "scope-declarator" | "package-declarator" | "package_declarator"
    )
}
