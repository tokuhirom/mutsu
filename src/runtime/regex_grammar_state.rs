//! The `regex` subsystem of ADR-10779: the state of the regex engine, grammar
//! parses and slang declarations that lives across calls -- the current match
//! cursor, the grammar's actions object and `make` value, the dynamic
//! variables a grammar rule declares, and the slang rules and declarators
//! defined so far.

use super::*;

/// Per rule key, the dynamic variables its body declares. Asked at every
/// rule call of a parse whose grammar declares any, so it hashes with Fx.
pub(crate) type RuleDynvarDecls = rustc_hash::FxHashMap<String, Vec<String>>;

/// One slang the program interpreter activated at parse time.
#[derive(Clone)]
pub(crate) struct ParseTimeSlangActivation {
    pub(crate) module: String,
    pub(crate) args: Option<Vec<crate::slang_link::SlangUseArg>>,
    pub(crate) rules: Vec<crate::slang_link::SlangRuleOverride>,
    pub(crate) declarators: Vec<crate::slang_link::SlangDeclarator>,
    pub(crate) supersede_keywords: Vec<String>,
    /// Whether the slang has productions a host runs (a hook, an action
    /// override, a wrapper): this interpreter hosts them (ADR-17558 slice 4b).
    pub(crate) hosted: bool,
    /// The roles the slang registered, grammar half and actions half, which
    /// its host composes.
    pub(crate) grammar_roles: Vec<Value>,
    pub(crate) action_roles: Vec<Value>,
}

#[derive(Default)]
pub(crate) struct RegexGrammarState {
    /// Grammar-rule overrides recorded by `$*LANG.define_slang` during a slang
    /// activation run (ADR-0026). Only ever populated in the dedicated
    /// activation sub-interpreter; read once by its thread runner.
    pub(crate) defined_slang_rules: Vec<crate::runtime::slang_activation::SlangRuleOverride>,
    /// The role values a slang registered through `define_slang`, grammar half
    /// and actions half, for the slang host to compose (ADR-15762 §2.2).
    pub(crate) slang_grammar_roles: Vec<Value>,
    pub(crate) slang_action_roles: Vec<Value>,
    /// The named languages a slang registered with `define_slang($name,
    /// $grammar, $actions)` for a name other than `MAIN`: `(name, grammar,
    /// actions)`, which the host's `FOREIGN-LANG` parses with (ADR-17741 §2.2).
    pub(crate) slang_named_languages: Vec<(String, Value, Value)>,
    /// Package declarators a slang grammar role registered via
    /// `token package_declarator:sym<name>` (ADR-0091). Populated by
    /// `$*LANG.define_slang` in both the activation sub-interpreter (where the
    /// parser reads them back to learn the keyword) and the ordinary
    /// interpreter (where the declaration protocol looks the HOW up in it).
    pub(crate) defined_slang_declarators: Vec<crate::runtime::slang_declarator::SlangDeclarator>,
    /// `$*LANG.set_how($pkgdecl, $HOW)`: the metaclass a package declaration
    /// of each kind is currently built with. Keyed by the `$*PKGDECL` name
    /// (`'role'`, `'test-hub'`, ...).
    pub(crate) slang_declarator_hows: ValueMap,
    /// While the program interpreter loads a slang module for the parse of a
    /// `use` (ADR-17558 slice 4): the module-load depth whose `EXPORT` hook
    /// registers the slang for that parse. A `define_slang` run at another
    /// depth is a dependency's own (#17267).
    pub(crate) slang_activation_depth: Option<usize>,
    /// The slangs the program interpreter activated for the parse, keyed by
    /// module and `use` arguments: what each `define_slang` registered, read
    /// by the parser that reached the `use` and by a later parse that starts
    /// with the same language (`$?LANG`).
    pub(crate) parse_time_slang_activations: Vec<ParseTimeSlangActivation>,
    /// `rule name -> its own `:my $*/%*/@*x = …;` declarations`, for the grammar
    /// currently being parsed. `establish_grammar_dynamic_vars` also evaluates
    /// them once into `env` (a parse-wide slot, which is what a non-declaring
    /// rule's action reads); this map is what lets the reduce walk give each
    /// *match* of a declaring rule its own binding on top of that, so a
    /// per-match `:my $*FINAL` is not read as the last match's value.
    pub(crate) grammar_rule_dynvar_decls: RuleDynvarDecls,
    /// The built invocant `.parse` hands its start rule (#10848).
    pub(crate) start_invocant: regex::regex_grammar_cursor::StartRuleInvocant,
    /// Value set by `make()` inside grammar action methods.
    /// Persists across env save/restore in method dispatch.
    pub(crate) action_made: Option<Value>,
    /// The `:actions` object of an in-progress `Grammar.parse`, if any. Set for
    /// the duration of a parse so that `<?{ ... }>` code assertions can run the
    /// relevant action method on a just-matched named capture and expose its
    /// `.made` result during parsing (raku runs actions incrementally at reduce
    /// time; mutsu otherwise only runs them post-parse). Saved/restored around
    /// nested/re-entrant parses.
    pub(crate) current_grammar_actions: Option<Value>,
    /// True while evaluating an embedded regex `{ ... }` code block from a grammar
    /// rule (`execute_regex_code_blocks`). Such a block closes over the lexical
    /// scope where the grammar was defined, so a bare free variable the compiler
    /// auto-qualified to the grammar package (`$x` -> `SetGlobal("G::x")`) must
    /// fall back to an existing outer lexical of the same bare name. Scopes that
    /// outer-lexical-write fallback to exactly this context so ordinary `our`/
    /// package-qualified writes elsewhere are unaffected.
    pub(crate) in_regex_code_block: bool,
    /// The next chunk compiled holds declarations of a pattern (`:my \y = 5`),
    /// whose variables are read back out of the env by name.
    pub(crate) hands_declarations_over: std::cell::Cell<bool>,
    /// The next code block is a rule's `:temp` / `:let` statement: what it
    /// saves belongs to the rule, so the block's end leaves it in
    /// `rule_let_saves` instead of restoring it.
    pub(crate) keep_let_saves: bool,
    /// What that statement saved, for the caller to take.
    pub(crate) rule_let_saves: Vec<crate::runtime::LetSaveEntry>,
    /// True while a regex code block or interpolation runs in
    /// `run_regex_sub_eval`: its body, owned by no code object, compiles under
    /// the import sets of the running code.
    pub(crate) in_regex_sub_eval: bool,
    /// The rule whose program the compiled engine is running a `{ … }` /
    /// `<?{ … }>` code atom of, when it runs one in a subrule frame: the
    /// code closes over the scope of the file declaring that rule (#13915,
    /// `Interpreter::with_rule_def_file`). Set right before the atom runs and
    /// taken by it.
    pub(crate) code_atom_rule: Option<crate::symbol::Symbol>,
    /// The dispatcher of the rule whose code the engine's current op runs, lent
    /// to that op (`lend_rule_dispatch`).
    pub(crate) rule_dispatch: Option<Box<crate::runtime::MethodDispatchFrame>>,
}

impl RegexGrammarState {
    /// A spawned thread starts with no match or grammar parse in progress and
    /// no slang declarations (as `spawn_clone` did field by field).
    // Cost: O(1).
    pub(crate) fn fork_for_thread(&self) -> Self {
        Self::default()
    }
}
