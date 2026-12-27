//! Whether a unit-level `BEGIN` can run when the parser reaches it, before the
//! unit's frame exists (ADR-17558 slice 5).
//!
//! The prologue runs a `BEGIN` in the unit's own frame, where it sees the
//! unit's lexicals in their static state, the routines and types the unit
//! declared ahead of it, and the imports of the `use`s before it. At parse time
//! none of that exists yet: the unit is not compiled, and a parse-time `use`
//! has loaded its module without importing it. So a `BEGIN` runs at parse time
//! only when its body reaches none of it. Then running it there is
//! indistinguishable from running it in the prologue, except for its order
//! against the `use`s around it, which is rakudo's.
//!
//! The body is *closed* when, compiled on its own ([`Scan`]):
//!
//! - it has no free lexical but plain `my` variables of the unit's top level
//!   (the caller runs it over parse-time copies of them and replays what it
//!   leaves into the unit's prologue, §7.17), and then makes no closure that
//!   could keep a copy: every other variable it reads or writes it declares
//!   itself, or is a dynamic variable (`%*ENV`), which is looked up at run
//!   time along the callers and in PROCESS, the same at parse time as in the
//!   prologue as long as the unit declares none of that name ahead of the
//!   `BEGIN` (that declaration is a prologue effect, which keeps the `BEGIN`
//!   in the prologue) and the compiler does not bind it (`$*R`, `$*CU`);
//! - every routine it calls is a core one the unit does not redeclare or
//!   import, or one a `use` the parser loaded ahead of it imports (the caller
//!   then runs that import ahead of the `BEGIN`, as the prologue would), and
//!   it calls none by a qualified name;
//! - it cannot reach a name dynamically (`EVAL`, `::($name)`, `CALLER::`);
//! - every type or bare term it names is a core one the unit has not
//!   redeclared or imported, or a package of the program its parse composed
//!   ahead of the `BEGIN`, which it may also change through its metaobject;
//! - it declares nothing the unit could see: no routine, package, type, `our`
//!   variable, no `use`, `need`, `import` or `require`, and no `BEGIN` of its
//!   own.

use super::body_imports::BodyImports;
use super::mentions::Mentions;
use super::scan::{Scan, is_core_routine};
use crate::ast::{Expr, Stmt};
use crate::ast_visit::{
    NameKind, Visit, VisitMut, walk_expr, walk_expr_mut, walk_stmt, walk_stmt_mut,
};

/// What a closed `BEGIN` body uses (see [`begin_body_core_names`]).
pub(crate) struct ClosedBegin {
    /// The core routines, types and terms it names. The unit must provide
    /// none of them (declare or import one of that name ahead of the `BEGIN`)
    /// for the body to be closed.
    pub(crate) core: Vec<String>,
    /// The routines it calls that `imported` answered for: a `use` loaded at
    /// parse time imports them, and the unit must not declare one of them.
    pub(crate) imported: Vec<String>,
    /// The unit's top-level variables it reads or writes (`unit_var` answered
    /// for them), by the compiler's name (`x`, `@a`).
    pub(crate) unit_vars: Vec<String>,
    /// The routines, terms and variables it reaches in the scope that called
    /// `Str.AST` (`caller` answered for them; ADR-18342 D2). The unit must
    /// declare none of them ahead of the `BEGIN`, which would shadow them.
    pub(crate) caller: Vec<String>,
    /// The package variables it reaches under `no strict`, undeclared, by
    /// the compiler's name (`package_var` answered for them): the run reads
    /// and writes them by name, as the unit does. The unit must declare none
    /// of them ahead of the `BEGIN`, which would make it a lexical.
    pub(crate) package_vars: Vec<String>,
    /// The `our` variables of the unit's packages it reaches by a qualified
    /// name (`$Pkg::x`; `package_our` answered for them): the run reaches
    /// them by name in the package store, which holds each stash entry from
    /// its static state on (ADR-20414 B1).
    pub(crate) package_ours: Vec<String>,
    /// The `our` variables of the scopes around it it reaches by their
    /// lexical name (`scope_our` answered for them), each with its stash
    /// entry's name in the package store: the run binds the name to the
    /// entry, and the declaration adopts it (ADR-20414 B1).
    pub(crate) scope_ours: Vec<(String, String)>,
    /// The program's own top-level routines it calls (`unit_sub` answered for
    /// them), which the loader installs ahead of it (ADR-20166 slice 4).
    pub(crate) unit_subs: Vec<String>,
    /// The routines the body declares itself, lexical to its block: the
    /// loader takes what they registered out again after the run.
    pub(crate) own_subs: Vec<String>,
    /// Whether it reaches names only at run time (an `EVAL` of source text, a
    /// `require`, a symbolic or `CALLER::` lookup): the run must see every
    /// name the unit declared so far, as its unit pad (ADR-20414 A2).
    pub(crate) dynamic: bool,
}

/// What the unit provides that a parse-time `BEGIN` may still reach.
pub(crate) struct UnitReach<'a> {
    /// Whether a `use` the parser loaded ahead of the `BEGIN` imports this
    /// routine.
    pub(crate) imported: &'a dyn Fn(&str) -> bool,
    /// Whether this is a plain `my` variable of the unit's top level declared
    /// ahead of the `BEGIN`.
    pub(crate) unit_var: &'a dyn Fn(&str) -> bool,
    /// Whether the scope the unit is compiled in provides this routine
    /// (`&name`), term or variable (the compiler's name): the scope that
    /// called `Str.AST`, which is the unit's outer scope (ADR-18342 D2).
    /// Nothing for the program's own unit, which has no outer scope.
    pub(crate) caller: &'a dyn Fn(&str) -> bool,
    /// Whether the scope the unit is compiled in provides this variable (the
    /// compiler's name), which the unit itself does not declare: `caller`'s
    /// variables (ADR-18342 D2).
    pub(crate) caller_var: &'a dyn Fn(&str) -> bool,
    /// Whether `$*REPO` reads the same at this `BEGIN` as in the unit's
    /// prologue: the program's parse, before any `use lib` of its own, whose
    /// prologue registers it in `$*REPO` (ADR-20166 slice 1).
    pub(crate) repo_unchanged: bool,
    /// Whether the unit variables the body reaches are the program's unit
    /// pad containers, which the unit adopts (ADR-20166 §2.1), rather than
    /// parse-time copies.
    pub(crate) unit_pad: bool,
    /// Whether this is a top-level `sub` of the program declared ahead of the
    /// `BEGIN`, which a parse-time install can take (ADR-20166 slice 4).
    pub(crate) unit_sub: &'a dyn Fn(&str) -> bool,
    /// Whether a name the body reaches only at run time (an `EVAL`, a
    /// symbolic or `CALLER::` lookup) finds the same thing at parse time as
    /// in the prologue: the program's unit has declared nothing yet, so such
    /// a name can only be an import or a core one (ADR-20166).
    pub(crate) dynamic_reach_ok: bool,
    /// Whether an `EVAL` of literal text may run, its text compiled against
    /// the unit pad as the parse has reached it: the program's top level. A
    /// name the text mentions that the unit declared but the pad does not
    /// model still refuses (ADR-20414 A2).
    pub(crate) literal_eval_ok: bool,
    /// Whether this is a package of the program that its parse composed
    /// ahead of the `BEGIN` (ADR-19959 §2.1, #20243), which the unit adopts.
    pub(crate) unit_type: &'a dyn Fn(&str) -> bool,
    /// Whether this undeclared variable (the compiler's name) is a package
    /// variable at the `BEGIN`: under `no strict`, which auto-declares it in
    /// the package `GLOBAL` (ADR-20414 B1).
    pub(crate) package_var: &'a dyn Fn(&str) -> bool,
    /// Whether this qualified variable (the compiler's name, `Pkg::x`) is a
    /// plain `our` variable of a package the unit finished ahead of the
    /// `BEGIN` (ADR-20414 B1).
    pub(crate) package_our: &'a dyn Fn(&str) -> bool,
    /// The unit's `our` variables and literal constants so far.
    pub(crate) unit_names: &'a crate::parser::UnitNames,
    /// The stash entry's name of this variable (the compiler's name) when
    /// its innermost declaration around the `BEGIN` is a plain `our` of a
    /// scope inside the unit's top level (ADR-20414 B1).
    pub(crate) scope_our: &'a dyn Fn(&str) -> Option<String>,
    /// Whether a scope around a nested `BEGIN` declares or binds this
    /// variable (by the compiler's name), which the text of a literal `EVAL`
    /// may not name yet.
    pub(crate) scope_declares_var: &'a dyn Fn(&str) -> bool,
    /// Whether this term's innermost declaration around a program's nested
    /// `BEGIN` is a literal term constant of a scope inside the unit's top
    /// level, whose value the run reads (#20758).
    pub(crate) scope_constant: &'a dyn Fn(&str) -> bool,
    /// Whether `GLOBAL::name` calls the `our sub` of a scope around a
    /// program's nested `BEGIN` that the run installs: its innermost
    /// declaration of `name`, which rakudo installs in `GLOBAL` as the parse
    /// reaches it (#20166).
    pub(crate) global_scope_sub: &'a dyn Fn(&str) -> bool,
    /// Whether a scope around a nested `BEGIN` declares a `token`, `rule` or
    /// `regex` of this name, which a regex in the body may call as a subrule
    /// and the run does not install.
    pub(crate) scope_token: &'a dyn Fn(&str) -> bool,
    /// Whether this qualified routine name (`Q::x`) is an `our sub` a
    /// parse-time compose of its package installed ahead of the `BEGIN`,
    /// which the unit adopts (ADR-20414 B1).
    pub(crate) package_sub: &'a dyn Fn(&str) -> bool,
    /// Whether `$*CU` and `$*R` read the same at this `BEGIN` as in the
    /// prologue: the parse of the program, of an `EVAL` or of a `Str.AST`
    /// unit, which keeps a pending compunit as the unit's `$*CU` (#20242).
    pub(crate) compile_dynamics: bool,
}

/// The names `body`, the body of a unit-level statement-form `BEGIN`, uses,
/// when it reaches nothing of its unit but core names and the routines
/// `imported` accepts (see the module docs); `None` when it reaches more.
// Cost: O(n), n = size of `body` and of the code it compiles to, plus one
// `imported` call per non-core callee.
pub(crate) fn begin_body_core_names(
    body: &[Stmt],
    bare: bool,
    reach: &UnitReach<'_>,
) -> Option<ClosedBegin> {
    let imported = reach.imported;
    // A blockless `BEGIN my $x = ...` declares into the unit's scope.
    let mut escapes = Escapes {
        found: false,
        bare,
        in_closure: 0,
    };
    for stmt in body {
        escapes.visit_stmt(stmt);
    }
    if escapes.found {
        return refused("it declares into the unit (an escaping declaration)");
    }
    // Source text a `Test` routine `EVAL`s in the caller reaches names the
    // scan cannot list, as an `EVAL` does.
    let evals_text = super::string_eval::evals_string_argument(body);
    if !reach.dynamic_reach_ok && evals_text {
        return refused("a Test routine EVALs source text");
    }
    let mentions = Mentions::of(body);
    // A metamethod may change a package the program's parse composed
    // (`K.^add_method(...)`): the unit adopts that package (ADR-19959 §2.2),
    // so the change is the one the prologue would have made (#20243).
    // An `EVAL` that may run at parse time compiles its text against the
    // unit pad as the parse has reached it (ADR-20414 A2): what the text
    // names or changes is what it finds then, as on rakudo.
    let eval_reach = reach.dynamic_reach_ok || reach.literal_eval_ok;
    let (changes_type, changes_unnamed_type, changed_types) = if eval_reach {
        (
            mentions.direct_changes_type,
            mentions.direct_changes_unnamed_type,
            &mentions.direct_changed_types,
        )
    } else {
        (
            mentions.changes_type,
            mentions.changes_unnamed_type,
            &mentions.changed_types,
        )
    };
    let changes_other_type = changes_type
        && (changes_unnamed_type || !changed_types.iter().all(|ty| (reach.unit_type)(ty)));
    if mentions.symbolic && !reach.dynamic_reach_ok {
        return refused("a symbolic lookup");
    }
    if let Some(term) = mentions.my_terms.iter().find(|term| !super::mentions::my_term_unbound(term, reach)) {
        return refused(format!("MY::{term} may find a term the run does not model"));
    }
    if mentions.has_begin {
        return refused("a BEGIN of its own");
    }
    if super::mentions::reads_outer_attribute(body) {
        return refused("it reads an attribute of the class around it");
    }
    if changes_other_type {
        return refused(format!(
            "it changes a type the parse did not compose ({})",
            changed_types.join(", ")
        ));
    }
    let mut names = Vec::new();
    let mut imported_names: Vec<String> = Vec::new();
    let mut caller_names: Vec<String> = Vec::new();
    let mut unit_subs: Vec<String> = Vec::new();
    let mut unit_consts: Vec<String> = Vec::new();
    let mut eval_vars: Vec<String> = Vec::new();
    let mut note_caller = |name: String| {
        if !caller_names.contains(&name) {
            caller_names.push(name);
        }
    };
    // What a `use` in the body imports is the body's own, as its `sub`s are;
    // so are the package a `require` loads and the symbols it imports, when
    // the loader may run it (ADR-20414 A2).
    let mut body_imports = BodyImports::default();
    for stmt in body {
        body_imports.visit_stmt(stmt);
    }
    if !reach.dynamic_reach_ok && !body_imports.required.is_empty() {
        return refused("a require the loader may not run");
    }
    // A `sub` the body declares is its own lexical: its calls are the body's
    // (the loader takes it out of the registry after the run).
    let own_subs: Vec<String> = mentions
        .names
        .iter()
        .filter(|(_, kind)| matches!(kind, NameKind::SubDecl))
        .map(|(name, _)| name.clone())
        .collect();
    let own_terms = super::own_terms::sigilless_bindings(body);
    // A `token`, `rule` or `regex` the body declares is its own lexical too,
    // and so is a scope's the loader declares again at the body's head: a
    // regex of the body calls it (the loader takes it out after the run).
    let own_tokens: Vec<String> = body
        .iter()
        .filter_map(|stmt| match stmt {
            Stmt::TokenDecl { name, .. } | Stmt::RuleDecl { name, .. } => Some(name.resolve().to_string()),
            _ => None,
        })
        .collect();
    // A written type (`Str:D`, `Int(Cool)`) reaches the types it names.
    let mentioned = super::type_names::split_type_names(&mentions.names);
    for (name, kind) in &mentioned {
        if matches!(kind, NameKind::Decl | NameKind::Regex) && own_tokens.contains(name) {
            continue;
        }
        // A token of a scope around it the loader does not declare again (one
        // that reads the scope, a `multi` or a parameterized one) keeps the
        // `BEGIN` in its place.
        if matches!(kind, NameKind::Regex) && (reach.scope_token)(name) {
            return refused(format!("a regex calls {name}, a token of a scope around it"));
        }
        // One of the unit's own is declared in the prologue.
        if matches!(kind, NameKind::Regex)
            && (reach.unit_names.token(name) || crate::parser::unit_declares_name(name))
        {
            return refused(format!("a regex calls {name}, which the unit declares"));
        }
        if own_subs.contains(name)
            || body_imports.names.contains(name)
            || body_imports.required.contains(name)
        {
            continue;
        }
        // A name only the literal text of an `EVAL` mentions is looked up when
        // that text compiles, against the unit pad (ADR-20414 A2): the pad
        // entry it names, if the unit declared one ahead of the `BEGIN`;
        // anything else is what the `EVAL` finds then, or fails to.
        if eval_reach && !mentions.direct.contains(name) {
            let var = match kind {
                NameKind::Var => Some(name.clone()),
                NameKind::ArrayVar => Some(format!("@{name}")),
                NameKind::HashVar => Some(format!("%{name}")),
                NameKind::CodeVar => Some(format!("&{name}")),
                // The variable an assignment, a `temp`/`let` or a
                // read-only mark names, by the compiler's name already.
                NameKind::AssignTarget | NameKind::TempTarget | NameKind::MarkReadonly => Some(name.clone()),
                _ => None,
            };
            match var {
                // One a scope around a nested one declares: the `EVAL` would
                // reach its parse-time copy, which it does not compile
                // against yet.
                // TODO: compile a nested `EVAL` against the scope copies, as
                // the top level's compiles against the unit pad (ADR-20414 A2).
                Some(var) if (reach.scope_declares_var)(&var) && !(reach.unit_var)(&var) => {
                    return refused(format!("its EVAL text names the scope variable {var}"));
                }
                Some(var) if reach.unit_pad && (reach.unit_var)(&var) => {
                    if !eval_vars.contains(&var) {
                        eval_vars.push(var);
                    }
                }
                // One the unit declared that the pad does not hold.
                Some(var) if !reach.dynamic_reach_ok && crate::parser::unit_declares_var(&var) => {
                    return refused(format!("its EVAL text names the unit variable {var} the pad does not hold"));
                }
                Some(_) => {}
                None if matches!(kind, NameKind::Call | NameKind::Term) && (reach.unit_sub)(name) => {
                    if !unit_subs.contains(name) {
                        unit_subs.push(name.clone());
                    }
                }
                None if matches!(kind, NameKind::Term)
                    && reach.unit_pad
                    && (reach.unit_var)(name)
                    && reach.unit_names.constant(name) =>
                {
                    if !unit_consts.contains(name) {
                        unit_consts.push(name.clone());
                    }
                }
                None if matches!(kind, NameKind::Type | NameKind::Term)
                    && (reach.unit_type)(name) => {}
                None if !reach.dynamic_reach_ok && crate::parser::unit_declares_name(name) => {
                    return refused(format!("its EVAL text names the unit symbol {name} the pad does not hold"));
                }
                None => {}
            }
            continue;
        }
        // A routine the unit declares ahead of it shadows a core term of
        // that name (see the callees below).
        if matches!(kind, NameKind::Term) && (reach.unit_sub)(name) {
            if !unit_subs.contains(name) {
                unit_subs.push(name.clone());
            }
            continue;
        }
        let core = match kind {
            NameKind::SubDecl | NameKind::Decl | NameKind::Attribute => false,
            NameKind::Type => {
                crate::known_types::is_known_type_constraint(name)
                    || crate::known_compound_types::is_known_compound_type(name)
                    || crate::rakuast::is_model_class(name)
            }
            NameKind::Term => {
                crate::known_types::is_known_type_constraint(name)
                    || crate::known_compound_types::is_known_compound_type(name)
                    || crate::rakuast::is_model_class(name)
                    || crate::runtime::Interpreter::is_builtin_function(name)
                    // A re-dispatcher named as a bare term (`callsame`).
                    || is_core_routine(crate::symbol::Symbol::intern(name))
                    || matches!(name.as_str(), "True" | "False" | "Nil" | "Empty" | "Inf" | "NaN")
                    // `EVAL` is compiled specially, not a builtin routine.
                    || (name == "EVAL" && eval_reach)
            }
            _ => continue,
        };
        if !core {
            // A routine an earlier parse-time `use` imports, named as a term
            // (`done-testing`).
            if matches!(kind, NameKind::Term) && imported(name) {
                if !imported_names.contains(name) {
                    imported_names.push(name.clone());
                }
                continue;
            }
            // A routine the program's top level declared ahead of it.
            if matches!(kind, NameKind::Term) && (reach.unit_sub)(name) {
                if !unit_subs.contains(name) {
                    unit_subs.push(name.clone());
                }
                continue;
            }
            // A term constant of a literal value the unit declared ahead of
            // it: its value, in the unit pad (ADR-20414 B1). So is one a
            // scope around it declared (#20758).
            if matches!(kind, NameKind::Term)
                && reach.unit_pad
                && (reach.unit_var)(name)
                && (reach.unit_names.constant(name) || (reach.scope_constant)(name))
            {
                if !unit_consts.contains(name) {
                    unit_consts.push(name.clone());
                }
                continue;
            }
            // A package the program's parse composed ahead of it (#20243).
            if matches!(kind, NameKind::Type | NameKind::Term) && (reach.unit_type)(name) {
                continue;
            }
            // A routine or term of the scope that called `Str.AST`.
            if matches!(kind, NameKind::Term | NameKind::Type) && (reach.caller)(name) {
                note_caller(name.clone());
                continue;
            }
            // A sigilless parameter or `my \x` the body binds itself
            // (`sub make(Mu \args) { args.elems }`), unless the unit
            // declares a term of that name too.
            if matches!(kind, NameKind::Term)
                && own_terms.iter().any(|own| own == name)
                && !crate::parser::unit_declares_name(name)
            {
                continue;
            }
            return refused(format!("it names {name} ({kind:?}), which is neither core nor reachable"));
        }
        names.push(name.clone());
    }
    // What the body's code reaches, with each call through a literal symbolic
    // lookup (`&::('helper').()`) read as the call `helper()` it makes.
    let static_body = static_symbolic_calls(body, reach.global_scope_sub);
    let body = static_body.as_slice();
    let mut scan = Scan::of(body);
    // What the patterns of the tokens it declares read and call is the
    // body's too: their code blocks run, and their interpolations are read,
    // when a regex of the body calls them (#20166).
    for stmt in body {
        if matches!(stmt, Stmt::TokenDecl { .. } | Stmt::RuleDecl { .. }) {
            match super::routine_copy::token_decl_reads(stmt) {
                Some(reads) => scan.merge(reads),
                None => return refused("it declares a token whose pattern the analysis cannot read"),
            }
        }
    }
    // So is what the code of its regex literals calls; the compiled body
    // lists the variables that code reads already.
    let literals = super::token_reads::TokenReads::of_literals(body);
    if !literals.is_without_code() {
        let mut calls = literals.scan();
        calls.free.clear();
        scan.merge(calls);
    }
    // A literal `EVAL` makes the body reflective; what its text reaches is
    // checked by name above, so only the rest of the body must not be.
    let literal_evals_only = reach.literal_eval_ok && !mentions.unreadable_eval && !mentions.symbolic;
    if scan.reflective
        && !reach.dynamic_reach_ok
        && !(literal_evals_only && !Scan::of(&without_evals(body)).reflective)
    {
        return refused("it is reflective");
    }
    // An `EVAL` of literal text reaches the pad entries that text names
    // (above); one whose text the scan cannot read, a symbolic lookup or a
    // `Test` routine's source text may reach any of them.
    let mut dynamic = evals_text || mentions.symbolic || mentions.unreadable_eval || scan.reflective;
    let mut unit_vars = unit_consts;
    let mut package_vars = Vec::new();
    let mut package_ours = Vec::new();
    let mut scope_ours: Vec<(String, String)> = Vec::new();
    for var in eval_vars {
        if !unit_vars.contains(&var) {
            unit_vars.push(var);
        }
    }
    // A closure's own topic falls back to the outer `$_` (a block called
    // with no argument), so compiled on its own the body lists `$_` as free
    // when only a closure reads it. That reach is the unit's `$_` in its
    // static state, the same at parse time as in the prologue; a read or
    // write of `$_` by the body itself still refuses (ADR-20166 slice 2).
    let topic_in_closures_only = scan.free().iter().any(|free| free.as_str() == "_")
        && !Scan::of(&without_closures(body))
            .free()
            .iter()
            .any(|free| free.as_str() == "_");
    for free in scan.free() {
        if topic_in_closures_only && free.as_str() == "_" {
            continue;
        }
        // The unit's `$!` and `$/`, which a `try` or a match in the body
        // sets: while the unit has declared nothing, nothing of it has run
        // that could have set them, the same at parse time as in the
        // prologue.
        // A top-level `BEGIN` of the program has its own `$_`, a fresh one
        // the run binds (ADR-20414): what it writes never reaches the unit's
        // run-time `$_`, as on rakudo.
        if reach.literal_eval_ok && free.as_str() == "_" {
            continue;
        }
        if eval_reach && matches!(free.as_str(), "!" | "/") {
            continue;
        }
        // A dynamic variable is looked up at run time, along the callers and
        // then in PROCESS, which are the same at parse time as in the
        // prologue, unless the unit declares it (a prologue effect, which
        // keeps this `BEGIN` in the prologue) or the compiler binds it.
        match crate::parser::dynamic_var_key(free.as_str()) {
            // A dynamic variable the unit declared ahead of it: its unit-pad
            // container, in its static state (ADR-20414 B1).
            Some(_) if reach.unit_pad && (reach.unit_var)(free.as_str()) => {
                push_unique(&mut unit_vars, free.resolve());
            }
            Some(key) if key == "$*REPO" && reach.repo_unchanged => {}
            // The program's compunit and resolver: a parse-time `BEGIN` reads
            // the pending compunit the parse fills (#20242).
            Some(key) if matches!(key.as_str(), "$*CU" | "$*R") && reach.compile_dynamics => {}
            Some(key) if !COMPILE_TIME_DYNAMICS.contains(&key.as_str()) => {}
            Some(key) => return refused(format!("it reads the compile-time dynamic {key}")),
            // (Once each: `%GLOBAL::h` names the same pad variable as `%h`.)
            None if (reach.unit_var)(free.as_str()) => push_unique(&mut unit_vars, free.resolve()),
            // `$GLOBAL::y` (`GLOBAL::<$y>`) of an `our $y` the unit declared
            // ahead of it is that variable's stash entry, which the unit pad
            // holds (ADR-20414 B1).
            None if reach.unit_pad
                && let Some(bare) = global_stash_var(free.as_str())
                && (reach.unit_var)(&bare)
                && reach.unit_names.our_var(&bare) =>
            {
                push_unique(&mut unit_vars, bare);
            }
            // A variable of the scope that called `Str.AST`: the run reads
            // and writes it there, by name.
            None if (reach.caller_var)(free.as_str()) => note_caller(free.resolve()),
            // An undeclared variable under `no strict` is the package's.
            None if (reach.package_var)(free.as_str()) => push_unique(&mut package_vars, free.resolve()),
            // `$Pkg::x` of an `our $x` of a package the unit finished ahead
            // of it: that package's stash entry (ADR-20414 B1).
            None if (reach.package_our)(free.as_str()) => push_unique(&mut package_ours, free.resolve()),
            // An `our` variable of a scope around it: its stash entry.
            None if let Some(key) = (reach.scope_our)(free.as_str()) => {
                if !scope_ours.iter().any(|(name, _)| name.as_str() == free.as_str()) {
                    scope_ours.push((free.resolve(), key));
                }
            }
            None => return refused(format!("it reaches the variable {free}, which is not the unit's")),
        }
    }
    // A closure made over a parse-time copy would keep the copy, not the
    // unit's variable. One that captures none of them (`{ .Str }`, `*.Str`)
    // keeps nothing of the unit (ADR-20166 slice 2), and one over the
    // program's own top-level variables captures their unit-pad containers,
    // which the unit adopts (slice 3).
    if !unit_vars.is_empty()
        && !reach.unit_pad
        && closure_captures_any(body, &unit_vars)
    {
        return refused("a closure keeps a parse-time copy of a unit variable");
    }
    for callee in &scan.callees {
        // A `require` loads through the parse-time loader, and an `EVAL`
        // compiles against the unit pad (ADR-20414 A2).
        if crate::sym_in!(*callee, "require" | "EVALFILE" | "EVAL") {
            let literal_eval = crate::sym_in!(*callee, "EVAL")
                && reach.literal_eval_ok
                && !mentions.unreadable_eval
                && !mentions.symbolic;
            if !reach.dynamic_reach_ok && !literal_eval {
                return refused(format!("it calls {callee} and may not reach names dynamically"));
            }
            // `EVALFILE`'s file is unreadable here.
            dynamic |= crate::sym_in!(*callee, "EVALFILE");
            if !crate::sym_in!(*callee, "EVAL") {
                continue;
            }
        }
        if own_subs.iter().any(|own| own == callee.as_str())
            // A `my &f` of the body, unless the unit has an `f` of its own.
            || (own_terms.iter().any(|own| own == callee.as_str())
                && !(reach.unit_sub)(callee.as_str())
                && !crate::parser::unit_declares_name(callee.as_str()))
            || body_imports.names.iter().any(|name| name == callee.as_str())
            || body_imports.required.iter().any(|name| name == callee.as_str())
        {
            continue;
        }
        // Bare `f()` and explicit `&f()` read the unit pad's `&f` cell;
        // the callee scan names it without the sigil.
        let code_var = format!("&{}", callee.as_str());
        if reach.unit_pad && (reach.unit_var)(&code_var) {
            if !unit_vars.contains(&code_var) {
                unit_vars.push(code_var);
            }
            continue;
        }
        // A core operator taken as a value (`&[==]`, `&infix:<cmp>`) is the
        // same routine at parse time as in the prologue, unless the unit
        // declares or imports one of that name, which the caller refuses
        // like any core name the unit provides.
        // So is a helper the compiler's lowering calls (`__mutsu_list_assign_rhs`
        // of a list assignment).
        // A routine the unit or a scope around it declares ahead of it
        // shadows a core one of that name (`sub get { ... }`), as a lexical
        // routine does on rakudo.
        if (reach.unit_sub)(callee.as_str()) {
            let name = callee.resolve();
            if !unit_subs.contains(&name) {
                unit_subs.push(name);
            }
        } else if scan.operator_callees.contains(callee)
            && !crate::runtime::Interpreter::is_builtin_function(callee.as_str())
            && !imported(callee.as_str())
        {
            // A word operator the unit declares: its routine is not core.
            return refused(format!("it uses the operator {callee}, which is neither core nor reachable"));
        } else if is_core_routine(*callee)
            || is_operator_name(callee.as_str())
            || callee.as_str().starts_with("__mutsu_")
            || crate::sym_in!(*callee, "EVAL")
        {
            names.push(callee.resolve());
        } else if imported(callee.as_str()) {
            let name = callee.resolve();
            if !imported_names.contains(&name) {
                imported_names.push(name);
            }
        } else if (reach.unit_sub)(callee.as_str()) {
            let name = callee.resolve();
            if !unit_subs.contains(&name) {
                unit_subs.push(name);
            }
        } else if (reach.caller)(callee.as_str()) {
            note_caller(callee.resolve());
        } else if (reach.package_sub)(callee.as_str()) {
            // Its body is closed (`package_subs_closed`), so it reaches
            // nothing that differs at parse time.
        } else {
            return refused(format!("it calls {callee}, which is neither core nor reachable"));
        }
    }
    Some(ClosedBegin {
        core: names,
        imported: imported_names,
        unit_vars,
        caller: caller_names,
        package_vars,
        package_ours,
        scope_ours,
        unit_subs,
        own_subs,
        dynamic,
    })
}

/// Refuse a body, naming why under `MUTSU_TRACE=begin`: the measurement
/// ADR-20166 §2.4's close condition reads.
// Cost: O(1) unless tracing.
fn refused(why: impl std::fmt::Display) -> Option<ClosedBegin> {
    crate::trace::trace_log!("begin", "the loader refuses it: {why}");
    None
}

/// Push `var` onto `vars` unless it is there already.
// Cost: O(v), v = `vars.len()`.
fn push_unique(vars: &mut Vec<String>, var: String) {
    if !vars.contains(&var) {
        vars.push(var);
    }
}

/// The unqualified name of `name`, a variable of `GLOBAL` spelled with its
/// package (`GLOBAL::y`, `OUR::y` at the unit's top level, `%GLOBAL::h`).
// Cost: O(n), n = the length of `name`.
fn global_stash_var(name: &str) -> Option<String> {
    // `@GLOBAL::a` / `%GLOBAL::h` keep their sigil: the unit's `@a` / `%h`.
    let (sigil, rest) = match name.as_bytes().first() {
        Some(b'@' | b'%') => name.split_at(1),
        _ => ("", name),
    };
    rest.strip_prefix("GLOBAL::")
        .or_else(|| rest.strip_prefix("OUR::"))
        .filter(|bare| !bare.is_empty() && !crate::qualified::is_qualified_str(bare))
        .map(|bare| format!("{sigil}{bare}"))
}

/// Whether `name` is an operator's categorical name (`infix:<==>`,
/// `prefix:«-»`).
// Cost: O(1).
fn is_operator_name(name: &str) -> bool {
    ["infix:", "prefix:", "postfix:", "circumfix:", "postcircumfix:"]
        .iter()
        .any(|category| {
            name.strip_prefix(category).is_some_and(|op| {
                (op.starts_with('<') && op.ends_with('>'))
                    || (op.starts_with('«') && op.ends_with('»'))
            })
        })
}

/// The dynamic variables the compile of the unit binds for its BEGIN-time
/// code (the resolver, the compunit, the grammar): a `BEGIN` that reads one
/// needs the compile it belongs to. `$*PACKAGE` is the package being
/// compiled, which the compile binds while it runs the `BEGIN`s of a package
/// body. `$*REPO` is the unit's module search chain, which its `use lib`s
/// extend at their prologue positions: until the parse meets one, it reads
/// the same at parse time ([`UnitReach::repo_unchanged`]).
const COMPILE_TIME_DYNAMICS: &[&str] = &[
    "$*R", "$*CU", "$*W", "$*LANG", "%*LANG", "$*REPO", "$*PACKAGE",
];

/// Finds what a `BEGIN` body could declare into, or load for, its unit.
struct Escapes {
    found: bool,
    /// The phaser has no block: any variable it declares is the unit's.
    bare: bool,
    /// How many closures the walk is inside: a variable declared there is
    /// the closure's own (#20166).
    in_closure: usize,
}

impl<'ast> Visit<'ast> for Escapes {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        // A `use` the parse already loaded (or `Test`, which a parse-time
        // `BEGIN` loads on demand, ADR-17558 §7.16) only imports, into the
        // block it stands in, which is the `BEGIN`'s own (ADR-20166); `use
        // lib` extends the process's search path.
        // So does a lexical pragma the block restores on exit (the loader
        // repeats its scopes' ones there, #20166).
        let block_import = matches!(stmt, Stmt::Use { module, site, .. }
            if (*site != 0 && module != "lib") || module == "Test")
            || (!self.bare && crate::parser::scope_pragma::repeat_of(stmt).is_some());
        self.found |= !block_import
            && matches!(
                stmt,
                Stmt::Use { .. }
                | Stmt::No { .. }
                | Stmt::Need { .. }
                | Stmt::Import { .. }
                | Stmt::Package { .. }
                | Stmt::ClassDecl { .. }
                | Stmt::VarDecl { is_our: true, .. }
                // An `END` the body registers outlives the `BEGIN` and reads
                // its lexicals when the program ends, which a parse-time run
                // does not keep for it.
                | Stmt::Phaser { kind: crate::ast::PhaserKind::End, .. }
        )
            || (self.bare && self.in_closure == 0 && matches!(stmt, Stmt::VarDecl { .. }));
        if !self.found {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !self.found {
            let closure = is_closure(expr);
            self.in_closure += usize::from(closure);
            walk_expr(self, expr);
            self.in_closure -= usize::from(closure);
        }
    }
}

/// Whether `body` makes a closure (a block, a pointy block, an anonymous
/// routine, a WhateverCode, a `sub`) that captures one of `unit_vars`: compiled
/// on its own, the closure has it among its free variables.
// Cost: O(n), n = size of `body`, plus a compile of each closure found.
pub(crate) fn closure_captures_any(body: &[Stmt], unit_vars: &[String]) -> bool {
    let mut finder = ClosureFinder::default();
    for stmt in body {
        finder.visit_stmt(stmt);
    }
    finder.closures.into_iter().any(|closure| {
        Scan::of(std::slice::from_ref(&closure))
            .free()
            .iter()
            .any(|free| unit_vars.iter().any(|var| free.as_str() == var))
    })
}

/// `body` with each call through a symbolic lookup of a literal routine name
/// (`&::('helper').(1)`) replaced by the call `helper(1)`: the lookup finds
/// at run time the routine the plain call names, as no declaration can come
/// between. So is a `GLOBAL::helper(1)` call of a scope's `our sub` the run
/// installs (`global_scope_sub`), and a `MY::name` lookup of a term nothing
/// binds is `Nil`. The run itself keeps the lookup.
// Cost: O(n), n = size of `body`.
fn static_symbolic_calls(body: &[Stmt], global_scope_sub: &dyn Fn(&str) -> bool) -> Vec<Stmt> {
    struct Rewrite<'a>(&'a dyn Fn(&str) -> bool);
    impl VisitMut for Rewrite<'_> {
        fn visit_expr_mut(&mut self, expr: &mut Expr) {
            if let Expr::CallOn { target, args } = expr
                && let Some(name) = super::mentions::literal_code_lookup(target)
            {
                *expr = Expr::Call {
                    name: crate::symbol::Symbol::intern(&name),
                    args: std::mem::take(args),
                    listop: false,
                };
            }
            if let Expr::Call { name, .. } = expr
                && let Some((package, bare)) = crate::qualified::split_qualified(*name)
                && crate::qualified::is_global_package(package)
                && (self.0)(bare.as_str())
            {
                *name = bare;
            }
            // `MY::name` of a term nothing binds (checked by the caller)
            // reads nothing.
            if super::mentions::my_term_lookup(expr).is_some() {
                *expr = Expr::Literal(crate::ast::Literal::NIL);
                return;
            }
            walk_expr_mut(self, expr);
        }
    }
    let mut rewritten = body.to_vec();
    for stmt in &mut rewritten {
        Rewrite(global_scope_sub).visit_stmt_mut(stmt);
    }
    rewritten
}

/// `body` with each `EVAL` call replaced by `Nil`: what the body reaches
/// apart from the text its `EVAL`s compile. The method form counts when its
/// invocant is a literal (`q[...].EVAL`), the one form [`Mentions`] reads the
/// text of; another invocant is an unreadable `EVAL` and refuses anyway.
// Cost: O(n), n = size of `body`.
fn without_evals(body: &[Stmt]) -> Vec<Stmt> {
    struct Strip;
    impl VisitMut for Strip {
        fn visit_expr_mut(&mut self, expr: &mut Expr) {
            let literal_method_eval = matches!(
                expr,
                Expr::MethodCall { target, name, args, modifier: None, .. }
                    if crate::sym_in!(*name, "EVAL")
                        && args.is_empty()
                        && matches!(target.as_ref(), Expr::Literal(v)
                            if matches!(v.view(), crate::ast::LitView::Str(_)))
            );
            if literal_method_eval || matches!(expr, Expr::Call { name, .. } if crate::sym_in!(*name, "EVAL")) {
                *expr = Expr::Literal(crate::ast::Literal::NIL);
            } else {
                walk_expr_mut(self, expr);
            }
        }
    }
    let mut stripped = body.to_vec();
    for stmt in &mut stripped {
        Strip.visit_stmt_mut(stmt);
    }
    stripped
}

/// `body` with each of its outermost closures replaced by `Nil`: what the body
/// itself reads, apart from what its closures do.
// Cost: O(n), n = size of `body`.
fn without_closures(body: &[Stmt]) -> Vec<Stmt> {
    struct Strip;
    impl VisitMut for Strip {
        fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
            // A `CATCH`/`CONTROL` handler's topic is the exception it
            // handles, its own, like a closure's: its `$_` is no read of the
            // unit's.
            if matches!(stmt, Stmt::SubDecl { .. } | Stmt::Catch(_) | Stmt::Control(_)) {
                *stmt = Stmt::Expr(Expr::Literal(crate::ast::Literal::NIL));
            } else if let Stmt::Given { topic, body, .. } = stmt {
                // A `given` binds its own topic: its body's `$_` is that one
                // (`will begin { $_ = 3 }`), but its topic expression is read
                // where it stands.
                body.clear();
                walk_expr_mut(self, topic);
            } else {
                walk_stmt_mut(self, stmt);
            }
        }

        fn visit_expr_mut(&mut self, expr: &mut Expr) {
            if is_closure(expr) {
                *expr = Expr::Literal(crate::ast::Literal::NIL);
            } else {
                walk_expr_mut(self, expr);
            }
        }
    }
    let mut stripped = body.to_vec();
    for stmt in &mut stripped {
        Strip.visit_stmt_mut(stmt);
    }
    stripped
}

/// Whether `expr` makes a closure: a block, a pointy block, an anonymous
/// routine, a WhateverCode.
// Cost: O(1).
fn is_closure(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::Block(_)
            | Expr::AnonSub { .. }
            | Expr::AnonSubParams { .. }
            | Expr::Lambda { .. }
            | Expr::WhateverCurry(..)
    )
}

/// The outermost closures of a body, each as a statement to compile alone.
#[derive(Default)]
struct ClosureFinder {
    closures: Vec<Stmt>,
}

impl<'ast> Visit<'ast> for ClosureFinder {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if matches!(stmt, Stmt::SubDecl { .. }) {
            self.closures.push(stmt.clone());
        } else {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if is_closure(expr) {
            self.closures.push(Stmt::Expr(expr.clone()));
        } else {
            walk_expr(self, expr);
        }
    }
}
