//! Post-parse check for redeclaring a lexical that is already bound to an outer
//! symbol *after it has been referenced* in the current scope.
//!
//! Rakudo raises a compile-time `X::Redeclaration::Outer`
//! ("Lexical symbol '$x' is already bound to an outer symbol...") when, within a
//! single lexical scope, a name is first *referenced* — resolving to a binding in
//! an enclosing scope — and then *redeclared* with `my`/`our`/`state`. For example:
//!
//! ```raku
//! sub s($i is copy) {
//!     for 1..3 {
//!         @array.push($i);   # references the outer (parameter) $i
//!         my $i = 1;         # ERROR: $i is already bound to an outer symbol
//!     }
//! }
//! ```
//!
//! The error fires only when *all three* hold in the same scope, in order:
//!   1. the name is declared in an *enclosing* scope (a `my`/`state`/param), and
//!   2. it is referenced in this scope *before* being redeclared here, and
//!   3. it is then redeclared with `my`/`state` in this scope.
//!
//! A same-scope redeclaration (no enclosing binding) is only a warning, and a
//! redeclaration *before* any reference is fine — so this walker tracks, per
//! lexical scope, the set of names referenced-as-outer so far, and checks each
//! `my`/`state` declaration against it.
//!
//! The walk is a [`VisitMut`] (ADR-10499), so it reaches every child; what it
//! decides is where scopes open (`visit.rs`). A false *positive* is only
//! possible if an in-scope declaration is missed, so every declaration form
//! (`my`/`state`, params, `for`/pointy/`whenever` loop variables, and inline
//! `do my $x`) is registered before the following statements are examined.
//! References held as source text (a `s///` quote-form replacement) are not
//! seen.
//!
//! The same walk also finds a variable used in its own declaration's
//! initializer (`my $x = $x + 1`), which rakudo rejects at compile time with
//! `X::Syntax::Variable::Initializer`: the new `$x` is already in scope there,
//! so the initializer could only ever read the not-yet-initialized binding. A
//! reference inside a nested code object (`my $x = sub { $x }`,
//! `my $x = do { $x }`) is legal -- it sees the new binding -- so only a
//! reference at the declaration's own scope depth counts. Dynamic variables
//! (`my $*X = $*X`) are exempt: rakudo lets that read the fresh `Any`.
//!
//! And it finds a `:=` to a parameter or a sigilless name (`rebind.rs`), and
//! a name declared twice in one scope (`redeclared.rs`) or a type in one
//! package (`redeclared_type.rs`), and a number of the
//! wrong type for its variable (`literal_type.rs`), an attribute's default of
//! the wrong type (`attribute_default.rs`), and a placeholder whose plain name
//! its block has used or declared before it (`placeholder.rs`).

mod anonymous_declarations;
mod attribute_default;
mod equivalent_multis;
mod errors;
mod heredoc;
mod heredoc_names;
mod imported_names;
mod item_trait;
mod literal_type;
mod native_default;
mod numeric_lineage;
mod placeholder;
mod rebind;
mod redeclared;
mod redeclared_type;
mod scope_place;
mod signature;
mod visit;

pub(in crate::parser) use equivalent_multis::EquivalentMulti;
pub use errors::{
    NO_BIND_TARGET, core_term_rebind, infix_after_routine_error, non_placeholder_error,
    qualified_rebind_error, scope_diagnostic_error, term_rebind_error,
};
pub(in crate::parser) use redeclared::RedeclarationWorry;

use crate::ast::var_marks::Redeclares;
use crate::ast::{SrcSpan, Stmt};
use crate::ast_visit::VisitMut;
use std::collections::HashSet;

/// A single lexical scope: names declared here so far, and names referenced here
/// that resolved to an enclosing scope (before any local redeclaration).
struct Scope {
    /// Tells this scope from a later one at the same depth (the heredoc
    /// checks compare scopes across the walk).
    id: u64,
    declared: HashSet<String>,
    /// The line each `my`/`state` declaration of this scope is on.
    decl_lines: std::collections::HashMap<String, i64>,
    ref_outer: HashSet<String>,
    /// Whether the walk is at one of its parameters, and the enclosing names
    /// that they read, which no parameter to the right may declare
    /// (`signature.rs`).
    in_signature: bool,
    signature_reads: HashSet<String>,
    /// Whether that is the default of a parameter with a signature of its own.
    in_destructured_default: bool,
    /// Whether each name this scope declares can be the target of `:=`.
    rebinds: std::collections::HashMap<String, rebind::Rebind>,
    /// The line of the first `&name := …` seen while nothing declared the
    /// routine: a declaration that follows in this scope refuses it.
    code_binds: std::collections::HashMap<String, i64>,
    /// What this scope declares, by symbol.
    symbols: rustc_hash::FxHashMap<std::borrow::Cow<'static, str>, redeclared::Declared>,
    /// The types it declares, by the name as written.
    types: std::collections::HashMap<String, redeclared_type::DeclaredType>,
    /// The terms it declares for their package (`our \x`), which a type may
    /// share the name of.
    package_terms: HashSet<String>,
    /// The constants it declares.
    constant_terms: HashSet<String>,
    /// The packages that are no types it declares, and the outermost ones of
    /// the qualified names (`x` of `class x::y`).
    packages: HashSet<String>,
    /// The names a `use` has put in it, a routine's and a variable's with the
    /// sigil.
    imported: std::collections::HashMap<String, imported_names::Imported>,
    /// Where the statement that holds the scope starts, and the first of its
    /// own.
    within: Option<u32>,
    first_statement: Option<u32>,
    /// Whether it goes on behind a `unit module A;`.
    after_unit_package: bool,
    /// The packages it declares with `my`.
    own_packages: HashSet<String>,
    /// The numeric types, with their smileys, of the scalars it declares.
    numeric_types: std::collections::HashMap<String, (literal_type::NumericType, &'static str)>,
    /// What it declares that a heredoc body may name, besides `declared`.
    names: heredoc_names::DeclaredNames,
    /// Its `multi sub` candidates.
    multis: equivalent_multis::Multis,
    kind: ScopeKind,
}

/// What a scope is the scope of.
#[derive(Clone, Copy, PartialEq, Eq)]
enum ScopeKind {
    Block,
    /// The body of a `sub`.
    Sub,
    /// The body of a method, which takes no placeholders.
    Method,
    /// The body of a block with parameters, which takes no `@_` or `%_`.
    Pointy,
    /// The header of a `loop`: its variables are the enclosing scope's.
    Header,
    /// No block of the source (`placeholder.rs`).
    Transparent,
}

impl Scope {
    fn new(id: u64) -> Self {
        Scope {
            package_terms: HashSet::new(),
            constant_terms: HashSet::new(),
            packages: HashSet::new(),
            imported: std::collections::HashMap::new(),
            within: None,
            first_statement: None,
            after_unit_package: false,
            id,
            declared: HashSet::new(),
            decl_lines: std::collections::HashMap::new(),
            ref_outer: HashSet::new(),
            in_signature: false,
            signature_reads: HashSet::new(),
            in_destructured_default: false,
            rebinds: std::collections::HashMap::new(),
            code_binds: std::collections::HashMap::new(),
            symbols: rustc_hash::FxHashMap::default(),
            types: std::collections::HashMap::new(),
            own_packages: HashSet::new(),
            numeric_types: std::collections::HashMap::new(),
            names: Default::default(),
            multis: Default::default(),
            kind: ScopeKind::Block,
        }
    }
}

/// A compile-time error the walk found.
#[derive(Debug, Clone)]
pub enum ScopeDiagnostic {
    /// `X::Redeclaration::Outer` for `(sigil+name, line, place)`.
    OuterRedeclaration(String, i64, Option<u32>),
    /// `X::Syntax::Variable::Initializer` for `(sigil+name, line)`.
    SelfInitializer(String, i64),
    /// `X::Bind::Rebind` for `(sigil+name, why, line)`.
    Rebind(String, rebind::Rebind, i64),
    /// `X::Syntax::InfixInTermPosition` on `line`: `:=` after the bare name of
    /// a routine.
    BindAfterRoutine(i64),
    /// `X::Bind` on `line`: the left side of `:=` is no variable.
    NoBindTarget(i64),
    /// `X::Syntax::Heredoc::HiddenName` for `(sigil+name, line)`.
    HeredocHiddenName(String, i64),
    /// `X::Syntax::Heredoc::AmbiguousName` for `(sigil+name, line)`.
    HeredocAmbiguousName(String, i64),
    /// `X::Placeholder::Mainline`, or `X::Placeholder::Block` in a block
    /// `nested` in the text, for `(placeholder, nested, line)` of a heredoc
    /// body written after its block.
    HeredocPlaceholder(String, bool, i64),
    /// `X::Redeclaration` of the variable `(sigil+name, line)`.
    /// The place is that of the second declaration, when it is known.
    RedeclaredSymbol(String, i64, Option<u32>),
    /// `X::Redeclaration` of a variable by `(placeholder, line)`.
    RedeclaredByPlaceholder(String, i64),
    /// `X::Placeholder::NonPlaceholder`; `routine` in a `sub`.
    NonPlaceholder {
        variable: String,
        placeholder: String,
        routine: bool,
        line: i64,
    },
    /// `X::Redeclaration` of the routine `(name, line, place)`, the place where
    /// its name ends.
    RedeclaredRoutine(String, i64, Option<u32>),
    /// `X::Declaration::Scope::Multi` on `line`: an `our multi` without a
    /// `proto`.
    OurMulti(i64),
    /// `X::Redeclaration` of the method `(name, line)`.
    RedeclaredMethod(String, i64),
    /// `X::Syntax::Number::LiteralType`.
    LiteralType(Box<literal_type::MistypedLiteral>),
    /// `X::TypeCheck::Attribute::Default`.
    AttributeDefault(Box<attribute_default::MistypedDefault>),
    /// `X::Comp::Trait::NotOnNative` for `is default`.
    NativeDefault(Box<native_default::NativeDefault>),
    /// `X::Comp::Trait::Invalid` for `is item` on the parameter
    /// `(sigil+name, line)`.
    ItemTrait(String, i64),
}

/// A declaration whose initializer is being walked.
struct Initializing {
    /// The declared key (`$x`, or `$*X` for a dynamic variable).
    key: String,
    /// The scope depth the declaration is in.
    depth: usize,
    /// Whether the initializer reads the new binding: from a nested code
    /// object for a lexical, from anywhere for a dynamic variable.
    sees_self: bool,
}

struct Ctx {
    /// What an `import` of each package of the unit installs.
    own_exports: std::collections::HashMap<String, std::rc::Rc<[crate::parser::InstalledName]>>,
    scopes: Vec<Scope>,
    line: i64,
    /// The statement the walk is at.
    statement: SrcSpan,
    /// Declarations whose initializer is being walked, innermost last.
    initializing: Vec<Initializing>,
    /// The keys whose own `where` clause is being walked, innermost last.
    declaring_where: Vec<String>,
    /// Whether the walk is inside the body of a `BEGIN`.
    in_begin: bool,
    /// Inside the statements a `:($a, $b) := …` was expanded to.
    in_signature_bind: bool,
    /// Inside a copy of a declaration that the walk has seen already.
    repeats_declaration: bool,
    /// The first offense found, if any.
    found: Option<ScopeDiagnostic>,
    /// The id the next scope gets.
    next_scope_id: u64,
    /// Anonymous declaration names are numbered across the compilation unit.
    anonymous_variables: u64,
    /// Heredocs whose body the walk has not reached yet.
    heredocs: Vec<heredoc::PendingHeredoc>,
    /// Names heredoc bodies used that scopes opened later on their line must
    /// not declare after the body.
    watches: Vec<heredoc::Watch>,
    /// The variables declared again, in source order.
    worries: Vec<RedeclarationWorry>,
    /// The `multi sub` candidates that tie, scope by scope.
    equivalent_multis: Vec<EquivalentMulti>,
    /// The types declared in packages.
    package_types: redeclared_type::PackageTypes,
}

impl Ctx {
    /// Register a reference to `key` in the current (innermost) scope. If the
    /// name is not declared here but *is* declared in some enclosing scope, it is
    /// an outer reference and recorded as such.
    fn reference(&mut self, key: String) {
        let depth = self.scopes.len();
        if depth == 0 {
            return;
        }
        self.note_signature_read(&key);
        // The `where` clause of `my $x where { $x ... }` is parsed before `$x`
        // exists, so a read of it there names no binding at all -- rakudo
        // rejects it at compile time -- unless an enclosing scope (or a scope
        // of the clause itself) declares one.
        if self.found.is_none()
            && self.declaring_where.contains(&key)
            && !self.scopes.iter().any(|s| s.declared.contains(&key))
        {
            self.found = Some(ScopeDiagnostic::SelfInitializer(key, self.line));
            return;
        }
        if let Some(init) = self.initializing.iter_mut().rev().find(|i| i.key == key) {
            if init.depth == depth {
                if self.found.is_none() {
                    self.found = Some(ScopeDiagnostic::SelfInitializer(key, self.line));
                }
                return;
            }
            // A nested code object in the initializer reads the new binding,
            // unless a scope in between declares its own `key`.
            let (from, to) = (init.depth, depth);
            if !self.scopes[from..to]
                .iter()
                .any(|s| s.declared.contains(&key))
            {
                init.sees_self = true;
            }
        }
        if self.scopes[depth - 1].declared.contains(&key) {
            return; // resolves locally
        }
        let outer = self.scopes[..depth - 1]
            .iter()
            .any(|s| s.declared.contains(&key));
        if outer {
            self.scopes[depth - 1].ref_outer.insert(key);
        }
    }

    /// Register a reference to the routine `name`, by `&name` or a call: from
    /// a nested code object in the initializer of `my &name` it reads the new
    /// binding. `variable`: written `&name`, which the initializer itself may
    /// not read.
    // Cost: O(i), i = declarations being initialized.
    fn reference_routine(&mut self, name: &str, variable: bool) {
        let line = self.line;
        let depth = self.scopes.len();
        if let Some(init) = self
            .initializing
            .iter_mut()
            .rev()
            .find(|i| i.key.strip_prefix('&') == Some(name))
        {
            if init.depth < depth {
                init.sees_self = true;
            } else if variable && self.found.is_none() {
                self.found = Some(ScopeDiagnostic::SelfInitializer(init.key.clone(), line));
            }
        }
    }

    /// Register a reference to the dynamic variable `key` (`$*X`): any read
    /// of it in its own declaration's initializer sees the new binding.
    fn reference_dynamic(&mut self, key: &str) {
        if let Some(init) = self.initializing.iter_mut().rev().find(|i| i.key == key) {
            init.sees_self = true;
        }
    }

    /// Register a `my`/`state` declaration of `key` in the current scope. If it
    /// was already referenced-as-outer here, that is the error, placed ahead of
    /// the name.
    fn declare(&mut self, key: String, marks: &crate::ast::var_marks::VarMarks) {
        let depth = self.scopes.len();
        if depth == 0 {
            return;
        }
        if self.found.is_none() && self.scopes[depth - 1].ref_outer.contains(&key) {
            let site = marks.declared_at;
            let at = match marks.signature_element {
                true => self.place_in_statement(&key),
                false => (site.is_some()).then(|| site.at.saturating_sub(key.len() as u32)),
            };
            let line = self.line_of(at);
            self.found = Some(ScopeDiagnostic::OuterRedeclaration(key.clone(), line, at));
        }
        self.scopes[depth - 1]
            .decl_lines
            .insert(key.clone(), self.line);
        self.scopes[depth - 1].declared.insert(key);
    }

    /// Register a declared name (param / loop var) without the outer-reference
    /// check — used when seeding a fresh scope with its parameters.
    fn seed(&mut self, key: String) {
        if let Some(scope) = self.scopes.last_mut() {
            scope.declared.insert(key);
        }
    }
}

/// Normalize a declaration/param name (`"i"`, `"@b"`, `"%c"`) to a sigil-keyed
/// form (`"$i"`, `"@b"`, `"%c"`), or `None` if it is a special/synthetic name we
/// do not track.
fn decl_key(name: &str) -> Option<String> {
    let (sigil, base) = match name.chars().next()? {
        '@' => ('@', &name[1..]),
        '%' => ('%', &name[1..]),
        '$' => ('$', &name[1..]),
        '&' => return None, // subs are hoisted; not subject to this rule
        _ => ('$', name),
    };
    normalized(sigil, base)
}

/// The key of a `&name` declaration whose initializer is walked. A routine's
/// name is not subject to the redeclaration rule, so nothing else has it.
fn code_key(name: &str) -> Option<String> {
    normalized('&', name.strip_prefix('&')?)
}

/// Build the tracked key for a reference of the given sigil and base name.
fn ref_key(sigil: char, base: &str) -> Option<String> {
    normalized(sigil, base)
}

fn normalized(sigil: char, base: &str) -> Option<String> {
    let first = base.chars().next()?;
    // Reject twigils, special variables, package-qualified names and synthetic
    // compiler-generated temporaries.
    if !(first.is_ascii_alphabetic() || first == '_') {
        return None;
    }
    if base == "_" || base.starts_with("__") || base.contains(':') {
        return None;
    }
    // Built by hand: `format!` drives the formatting machinery for what is
    // one char and one str, once per declaration and reference (#19807).
    let mut key = String::with_capacity(sigil.len_utf8() + base.len());
    key.push(sigil);
    key.push_str(base);
    Some(key)
}

/// Returns the first `my`/`state` redeclaration of a referenced outer symbol or
/// self-referencing initializer, or `None` if there is no such offense.
///
/// Also marks each declaration whose initializer reads the new binding (see
/// [`Initializing::sees_self`]) with `VarMarks::init_sees_self`, so the
/// compiler resolves those reads to it.
// Cost: O(n * d), n = size of the program's tree, d = lexical scope depth.
pub fn find_scope_diagnostic(stmts: &mut [Stmt]) -> Option<ScopeDiagnostic> {
    let mut scan = UnitScan::new();
    for stmt in stmts.iter_mut() {
        scan.scan(stmt);
    }
    scan.finish();
    scan.0.found
}

/// [`find_scope_diagnostic`] fed one top-level statement at a time
/// (`unit_passes`): the unit's scope stays open across them.
pub(in crate::parser) struct UnitScan(Ctx);

impl UnitScan {
    // Cost: O(1).
    pub(in crate::parser) fn new() -> Self {
        let mut ctx = Ctx {
            own_exports: std::collections::HashMap::new(),
            scopes: vec![Scope::new(0)],
            line: 0,
            statement: SrcSpan::NONE,
            initializing: Vec::new(),
            declaring_where: Vec::new(),
            in_begin: false,
            in_signature_bind: false,
            repeats_declaration: false,
            found: None,
            next_scope_id: 1,
            anonymous_variables: 0,
            heredocs: Vec::new(),
            watches: Vec::new(),
            worries: Vec::new(),
            equivalent_multis: Vec::new(),
            package_types: Default::default(),
        };
        ctx.imply_unit_names();
        UnitScan(ctx)
    }

    /// The unit ended: settle the heredoc checks still waiting for a body.
    // Cost: O(h·k·d + w), h = pending heredocs, k = names per body, d =
    // scope depth, w = watches.
    pub(in crate::parser) fn finish(&mut self) {
        self.0.finish_heredocs();
        self.0.settle_multis();
    }

    /// The unit's next top-level statement.
    // Cost: O(s·d), s = size of the statement, d = lexical scope depth.
    pub(in crate::parser) fn scan(&mut self, stmt: &mut Stmt) {
        walk_listed(stmt, &mut self.0);
    }

    /// The variables declared again so far.
    // Cost: O(1).
    pub(in crate::parser) fn take_worries(&mut self) -> Vec<RedeclarationWorry> {
        std::mem::take(&mut self.0.worries)
    }

    /// The `multi sub` candidates that tie, in source order.
    // Cost: O(w log w), w = the worries.
    pub(in crate::parser) fn take_equivalent_multis(&mut self) -> Vec<EquivalentMulti> {
        let mut worries = std::mem::take(&mut self.0.equivalent_multis);
        worries.sort_by_key(|worry| worry.at);
        worries
    }

    /// The first offense found so far.
    // Cost: O(1).
    pub(in crate::parser) fn found(&self) -> Option<&ScopeDiagnostic> {
        self.0.found.as_ref()
    }
}

/// Walks a statement list in order, so each declaration is registered before
/// the statements after it are examined.
fn walk_list(stmts: &mut [Stmt], ctx: &mut Ctx) {
    for stmt in stmts.iter_mut() {
        walk_listed(stmt, ctx);
    }
}

/// One statement of a list.
fn walk_listed(stmt: &mut Stmt, ctx: &mut Ctx) {
    // The compiler's `my @a := @^a;` declares nothing the source does.
    if crate::ast::placeholder_names::is_plain_name_bind(stmt) {
        return;
    }
    // `my \x = ...` lowers to a `VarDecl` of `x` marked as a sigilless
    // term. The sigilless `x` is a different symbol from `$x`, so the
    // initializer may freely read `$x`.
    let sigilless = matches!(
        stmt,
        Stmt::VarDecl { marks, .. } if marks.term != crate::ast::var_marks::TermMark::No
    );
    if sigilless {
        walk_var_decl(stmt, false, ctx);
    } else {
        ctx.visit_stmt_mut(stmt);
    }
}

/// The key a dynamic declaration (`*X`, `@*X`) is read back under.
fn dynamic_key(sigil: char, name: &str) -> Option<String> {
    name.starts_with('*').then(|| format!("{sigil}{name}"))
}

/// Split a declared name into its sigil and the rest (`"x"` is a `$`).
fn split_sigil(name: &str) -> (char, &str) {
    match name.chars().next() {
        Some(c @ ('@' | '%' | '$')) => (c, &name[1..]),
        _ => ('$', name),
    }
}

/// Walk a declaration; `check_self` arms the self-initializer check.
fn walk_var_decl(stmt: &mut Stmt, check_self: bool, ctx: &mut Ctx) {
    ctx.number_anonymous_declaration(stmt);
    ctx.note_var_decl(stmt);
    let redeclares = ctx.check_redeclared_variable(stmt);
    ctx.check_declared_literal(stmt);
    ctx.check_native_variable_default(stmt);
    ctx.note_multi_type_constant(stmt);
    let Stmt::VarDecl {
        anonymous: _,
        name,
        expr,
        type_constraint: _,
        is_state,
        is_our,
        is_dynamic: _,
        is_export: _,
        export_tags: _,
        custom_traits,
        has_initializer,
        constant: _,
        bind: _,
        marks,
        where_constraint,
    } = stmt
    else {
        return;
    };
    if redeclares != Redeclares::No {
        marks.redeclares = redeclares;
        // `state $x` of a variable the scope has makes none.
        *is_state &= *has_initializer;
    }
    let key = decl_key(name);
    // A `where` clause is parsed before the variable is introduced (rakudo
    // reports `my $x where $x` as an undeclared `$x`), so it reads the
    // enclosing bindings -- and a read of the variable itself, with no
    // enclosing binding of that name, is that error.
    if let Some(e) = where_constraint {
        let armed = key.clone().inspect(|k| ctx.declaring_where.push(k.clone()));
        ctx.visit_expr_mut(e);
        if armed.is_some() {
            ctx.declaring_where.pop();
        }
    }
    if let Some(key) = &key {
        if *is_our && !marks.declared_at.is_some() {
            // A constant, or a declaration the parser made: recorded so later
            // references resolve locally.
            ctx.seed(key.clone());
        } else {
            ctx.declare(key.clone(), marks);
        }
    }
    // The declared name is in scope for its own initializer, so walk the RHS
    // *after* declaring (a self-reference is then local, not outer) -- and a
    // direct self-reference there is `X::Syntax::Variable::Initializer`.
    let (sigil, bare) = split_sigil(name);
    let check_self = check_self && !marks.method_assign_decl;
    let armed_key = if check_self {
        key.or_else(|| dynamic_key(sigil, bare))
            .or_else(|| code_key(name))
    } else {
        None
    };
    let armed = armed_key.is_some();
    if let Some(key) = armed_key {
        ctx.initializing.push(Initializing {
            key,
            depth: ctx.scopes.len(),
            sees_self: false,
        });
    }
    ctx.visit_expr_mut(expr);
    // `is default(...)` and other trait arguments are part of the declaration.
    for arg in custom_traits.iter_mut().filter_map(|(_, arg)| arg.as_mut()) {
        ctx.visit_expr_mut(arg);
    }
    if armed
        && let Some(init) = ctx.initializing.pop()
        && init.sees_self
    {
        marks.init_sees_self = true;
    }
}
