//! A name declared twice in one scope.
//!
//! For a plain variable (`my $x; my $x`) that is a worry: the second
//! declaration names the variable the first one made. For a variable of a
//! group (`my $x; my ($x, $y)`), a sigilless one, a constant, and a routine
//! that meets a `&` variable or parameter of its name, it is
//! `X::Redeclaration`.
//!
//! What a scope declares without writing it counts too: `$_` in every block
//! that takes a topic, `$/` and `$!` in a routine.

use super::rebind::param_rebinds;
use super::{Ctx, Scope, ScopeDiagnostic};
use crate::ast::parsed::BlockParams;
use crate::ast::var_marks::{DeclSite, Redeclares, TermMark};
use crate::ast::{ConstantSigil, Expr, LitView, SignatureDecl, SrcSpan, Stmt};

/// What declared a name of a scope.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Declared {
    /// A parameter, or a variable the scope has without a declaration.
    Implied,
    /// A variable declaration, by its place in the source.
    Variable(DeclSite),
    /// A routine. `site` is where its name stands, `None` for a declaration
    /// the parser made.
    Routine {
        kind: RoutineKind,
        site: Option<SrcSpan>,
    },
}

/// How a routine shares its name with others.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum RoutineKind {
    /// The only one of its name.
    Only,
    /// `sub f { ... }`: the same, and a later one with a body completes it.
    Stub,
    Multi,
    Proto,
}

impl RoutineKind {
    // Cost: O(1).
    pub(super) fn of(multi: bool, stub: bool) -> Self {
        match (multi, stub) {
            (true, _) => RoutineKind::Multi,
            (false, true) => RoutineKind::Stub,
            (false, false) => RoutineKind::Only,
        }
    }

    // Cost: O(1).
    pub(super) fn is_family(self) -> bool {
        matches!(self, RoutineKind::Multi | RoutineKind::Proto)
    }

    /// Whether a routine of this kind may be declared after one of the kind
    /// `earlier` in the same scope.
    // Cost: O(1).
    fn may_follow(self, earlier: Self) -> bool {
        match self {
            RoutineKind::Multi => earlier.is_family(),
            RoutineKind::Proto => false,
            RoutineKind::Only | RoutineKind::Stub => earlier == RoutineKind::Stub,
        }
    }
}

/// A "Redeclaration of symbol" worry.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(in crate::parser) struct RedeclarationWorry {
    pub symbol: String,
    pub line: i64,
    /// Where the declared name ends.
    pub at: u32,
}

/// The names a routine has besides its parameters.
const ROUTINE_NAMES: [&str; 3] = ["$_", "$/", "$!"];
/// The names the unit's own scope has.
const UNIT_NAMES: [&str; 6] = ["$_", "$/", "$!", "$\u{a2}", "@_", "%_"];

/// The symbol a declared name (`x`, `@x`, `*x`) stands for, `\x` for a
/// sigilless one; `None` for a name the compiler made up.
// Cost: O(|name|).
fn symbol(name: &str, sigilless: bool) -> Option<String> {
    let base = name.trim_start_matches(['@', '%', '$', '&', '\\']);
    if base.is_empty() || base.starts_with("__") || base.contains("::") {
        return None;
    }
    if sigilless {
        return Some(format!("\\{base}"));
    }
    Some(match name.starts_with(['@', '%', '$', '&']) {
        true => name.to_string(),
        false => format!("${name}"),
    })
}

// Cost: O(1).
fn is_slurpy(symbol: &str) -> bool {
    matches!(symbol, "@_" | "%_")
}

impl Ctx {
    /// Records that `symbol` is declared here, and answers what its scope had
    /// under that name. A declaration in the header of a `loop` is the
    /// enclosing scope's.
    // Cost: O(1).
    fn declare_symbol(&mut self, symbol: String, now: Declared) -> Option<Declared> {
        let scope: &mut Scope = self
            .scopes
            .iter_mut()
            .rev()
            .find(|s| s.kind != super::ScopeKind::Header)?;
        scope.symbols.insert(symbol.into(), now)
    }

    /// Whether `symbol` is the `@_` or `%_` of code outside a routine, which
    /// has none before it is named: `my ($a, @_)` repeats nothing.
    // Cost: O(1).
    fn is_unread_slurpy(&self, symbol: &str, earlier: Option<Declared>) -> bool {
        let routine = self.scopes.last().is_some_and(|scope| match scope.kind {
            super::ScopeKind::Sub => true,
            super::ScopeKind::Method => symbol == "%_",
            _ => false,
        });
        !routine && earlier == Some(Declared::Implied) && is_slurpy(symbol)
    }

    // Cost: O(1).
    fn in_sub(&self) -> bool {
        self.scopes
            .last()
            .is_some_and(|scope| scope.kind == super::ScopeKind::Sub)
    }

    // Cost: O(1).
    fn in_method(&self) -> bool {
        self.scopes
            .last()
            .is_some_and(|scope| scope.kind == super::ScopeKind::Method)
    }

    /// Whether `symbol` is an `@_` or `%_` the innermost scope cannot take as a
    /// parameter: a pointy block has the ones it wrote, a method only `%_`.
    // Cost: O(1).
    fn lacks_slurpy(&self, symbol: &str) -> bool {
        self.scopes.last().is_some_and(|scope| {
            let refused = match scope.kind {
                super::ScopeKind::Pointy => is_slurpy(symbol),
                super::ScopeKind::Method => symbol == "@_",
                _ => false,
            };
            refused && !scope.symbols.contains_key(symbol)
        })
    }

    // Cost: O(n), n = the names.
    fn imply(&mut self, names: &[&'static str]) {
        if let Some(scope) = self.scopes.last_mut() {
            let implied = names.iter().map(|n| ((*n).into(), Declared::Implied));
            scope.symbols.extend(implied);
        }
    }

    /// The innermost scope is the unit's.
    // Cost: O(1).
    pub(super) fn imply_unit_names(&mut self) {
        self.imply(&UNIT_NAMES);
    }

    /// The innermost scope is a routine's.
    // Cost: O(1).
    pub(super) fn imply_routine_names(&mut self) {
        self.imply(&ROUTINE_NAMES);
        if let Some(scope) = self.scopes.last_mut() {
            scope.kind = super::ScopeKind::Sub;
        }
    }

    /// The innermost scope is a block that takes its topic as `$_`.
    // Cost: O(1).
    pub(super) fn imply_topic(&mut self) {
        self.imply(&["$_"]);
    }

    /// The innermost scope is the block `block`, which takes its topic as
    /// `$_` when `topic` and nothing else names it.
    // Cost: O(p), p = parameters.
    pub(super) fn imply_block_names(&mut self, params: &BlockParams, topic: bool) {
        match params {
            BlockParams::None if topic => self.imply_topic(),
            BlockParams::None => {}
            BlockParams::List(defs) => {
                self.mark_kind(super::ScopeKind::Pointy);
                self.note_params(param_rebinds(defs));
            }
            BlockParams::Topic { name, def } => {
                self.mark_kind(super::ScopeKind::Pointy);
                if let Some(name) = name {
                    self.imply_param(name, name.starts_with('\\'));
                }
                self.note_params(param_rebinds(def.as_deref()));
            }
        }
    }

    /// The innermost scope has the parameter `name`.
    // Cost: O(|name|).
    pub(super) fn imply_param(&mut self, name: &str, sigilless: bool) {
        if let Some(symbol) = symbol(name, sigilless)
            && let Some(scope) = self.scopes.last_mut()
        {
            scope.symbols.insert(symbol.into(), Declared::Implied);
        }
    }

    /// Records the lexical name of an attribute without a twigil, `has $x`.
    // Cost: O(|name|).
    pub(super) fn imply_bare_attribute(&mut self, stmt: &Stmt) {
        if let Stmt::HasDecl {
            name,
            sigil,
            is_alias: true,
            ..
        } = stmt
        {
            self.imply_param(&format!("{sigil}{name}"), false);
        }
    }

    /// Checks the variable a `Stmt::VarDecl` declares against what its scope
    /// has already, and records it. Answers which variable a plain `my` names
    /// again.
    // Cost: O(|name|).
    pub(super) fn check_redeclared_variable(&mut self, stmt: &Stmt) -> Redeclares {
        let Stmt::VarDecl {
            name,
            expr,
            marks,
            constant,
            anonymous,
            is_our,
            ..
        } = stmt
        else {
            return Redeclares::No;
        };
        // The halves of a declaration a `BEGIN` split are one declaration.
        if self.repeats_declaration
            || *anonymous
            || marks.static_half
            || marks.static_bind_half
            || marks.begin_static
        {
            return Redeclares::No;
        }
        // The name of a label (`ast::scope_labels`), which its statement takes.
        if marks.sigilless_decl && !marks.declared_at.is_some() && matches!(expr, Expr::Host(_)) {
            return Redeclares::No;
        }
        let sigilless = marks.term != TermMark::No
            || marks.sigilless_decl
            || *constant == Some(ConstantSigil::Term);
        let Some(symbol) = symbol(name, sigilless) else {
            return Redeclares::No;
        };
        let site = marks.declared_at;
        // A constant is declared behind its value.
        let end = match constant {
            Some(_) => self.statement.is_some().then_some(self.statement.to),
            None => (marks.sigilless_decl && site.is_some()).then_some(site.at),
        };
        let line = self.line
            + end
                .and_then(|end| {
                    crate::parser::primary::span_text::line_between(self.statement.from, end)
                })
                .unwrap_or(0);
        let fatal = marks.signature_element || marks.sigilless_decl || constant.is_some();
        // Anything else is a declaration the parser made, such as the
        // parameter of a `given` block.
        let written = fatal || site.is_some();
        // `constant &g := &f` gives a routine another name, which more `multi`
        // candidates of that name extend.
        let value = match expr {
            Expr::Spelled(spelled) => &spelled.expr,
            expr => expr,
        };
        // A lexical a slang's action merged (`merge-generated-lexical-declaration`)
        // is bound to the type object itself, which no source text spells. A
        // later merge of the name takes its place.
        let generated = marks.sigilless_decl
            && matches!(value.peel_parens(), Expr::Literal(literal)
                if matches!(literal.view(), LitView::Package(_) | LitView::Other));
        let renames = *constant == Some(ConstantSigil::Code) && matches!(value, Expr::CodeVar(_));
        let now = match written {
            _ if renames => Declared::Routine {
                kind: RoutineKind::Multi,
                site: site.is_some().then_some(SrcSpan {
                    from: site.at,
                    to: site.at,
                }),
            },
            true => Declared::Variable(site),
            false => Declared::Implied,
        };
        // `enum L <a>; constant a = 1;`, `a: for 1 { }; constant a = 1;`,
        // `class a { }; my \a = 1;`
        if let Some(term) = symbol.strip_prefix('\\')
            && written
            && !generated
            && (self.has_fixed_name(term, !*is_our || constant.is_some())
                || (!*is_our || constant.is_some())
                    && (self.has_package(term) || self.imported_name(term).is_some()))
        {
            self.refuse_term_and_type(term);
        }
        if let Some(term) = symbol.strip_prefix('\\')
            && *is_our
            && constant.is_none()
        {
            self.note_package_term(term);
        }
        if let Some(term) = symbol.strip_prefix('\\')
            && constant.is_some()
            && let Some(scope) = self.scopes.last_mut()
        {
            scope.constant_terms.insert(term.to_string());
        }
        if written && !generated {
            self.refuse_imported_variable(&symbol);
        }
        if written && self.found.is_none() && self.has_enum_value(&symbol) {
            self.found = Some(ScopeDiagnostic::RedeclaredSymbol(symbol, line, end));
            return Redeclares::No;
        }
        if !fatal && written && self.found.is_none() && self.lacks_slurpy(&symbol) {
            self.found = Some(ScopeDiagnostic::RedeclaredByPlaceholder(symbol, line));
            return Redeclares::No;
        }
        // A routine or a block has an `@_` and a `%_` as soon as they are named.
        let implied = (!fatal && is_slurpy(&symbol)).then_some(Declared::Implied);
        let Some(earlier) = self.declare_symbol(symbol.clone(), now).or(implied) else {
            return Redeclares::No;
        };
        let same_declaration = site.is_some() && earlier == now;
        let free = marks.signature_element && self.is_unread_slurpy(&symbol, Some(earlier));
        if !written || same_declaration || generated || free {
            return Redeclares::No;
        }
        // `sub f { my ($a, $/) }` is a worry, which the group has reported.
        if marks.signature_element && self.has_unwritten(&symbol, earlier) && self.in_sub() {
            return Redeclares::No;
        }
        let family = matches!(earlier, Declared::Routine { kind, .. } if kind.is_family());
        if fatal || family {
            if self.found.is_none() {
                self.found = Some(match symbol.strip_prefix('&') {
                    Some(routine) if family => {
                        ScopeDiagnostic::RedeclaredRoutine(routine.to_string(), line, None)
                    }
                    _ => ScopeDiagnostic::RedeclaredSymbol(
                        symbol.trim_start_matches('\\').to_string(),
                        line,
                        end,
                    ),
                });
            }
            return Redeclares::No;
        }
        if site.worries {
            // Rakudo points before a name the scope has without a declaration.
            let at = match self.has_unwritten(&symbol, earlier) {
                true => site.at - symbol.len() as u32,
                false => site.at,
            };
            self.worries.push(RedeclarationWorry {
                symbol,
                line: self.line_of(Some(at)),
                at,
            });
        }
        match earlier {
            Declared::Implied => Redeclares::Parameter,
            Declared::Variable(_) => Redeclares::Variable,
            Declared::Routine { .. } => Redeclares::No,
        }
    }

    /// Whether `symbol`, which its scope had as `earlier`, is the `$_`, `$/` or
    /// `$!` a sub or a block has of its own.
    // Cost: O(1).
    fn has_unwritten(&self, symbol: &str, earlier: Declared) -> bool {
        earlier == Declared::Implied
            && ROUTINE_NAMES.contains(&symbol)
            && self.scopes.len() > 1
            && self
                .scopes
                .last()
                .is_some_and(|scope| scope.kind != super::ScopeKind::Method)
    }

    /// Checks the `@!`, `%/`, `&!`, … of a group, which no code can name and
    /// the tree has without a name: a second group of the scope may not declare
    /// one again.
    // Cost: O(n) for a group without one, n = the group's variables, else
    // O(n + s), s = length of the statement.
    fn check_redeclared_error_variables(&mut self, group: &SignatureDecl) {
        let unnamed = |name: &str| {
            let name = name.trim_start_matches(['@', '%', '&']);
            name.starts_with("__ANON_") && !name.starts_with("__ANON_STATE")
        };
        if !group.declared_at.is_some() || !group.vars.iter().any(|var| unnamed(&var.name)) {
            return;
        }
        let now = Declared::Variable(group.declared_at);
        for symbol in ["@!", "%!", "&!", "@/", "%/", "&/"] {
            let Some(place) = self.place_in_group(symbol, group.declared_at.at) else {
                continue;
            };
            let earlier = self.declare_symbol(symbol.to_string(), now);
            if self.found.is_none() && earlier.is_some_and(|earlier| earlier != now) {
                let at = Some(place + symbol.len() as u32);
                let line = self.line_of(at);
                self.found = Some(ScopeDiagnostic::RedeclaredSymbol(
                    symbol.to_string(),
                    line,
                    at,
                ));
            }
        }
    }

    /// Checks the variables of a group (`my ($x, $y)`), and records them.
    // Cost: O(n), n = the group's variables.
    pub(super) fn check_redeclared_group(&mut self, group: &SignatureDecl) {
        if self.repeats_declaration {
            return;
        }
        self.check_redeclared_error_variables(group);
        let mut seen = std::collections::HashSet::new();
        for var in &group.vars {
            let Some(symbol) = symbol(&var.name, var.sigilless) else {
                continue;
            };
            self.refuse_imported_variable(&symbol);
            let now = Declared::Variable(group.declared_at);
            let earlier = self.declare_symbol(symbol.clone(), now);
            // The same declaration met again (`BEGIN my ($a, $b) = …` stands
            // beside its replay).
            let repeated =
                group.declared_at.is_some() && !seen.contains(&symbol) && earlier == Some(now);
            seen.insert(symbol.clone());
            let free = self.is_unread_slurpy(&symbol, earlier);
            // A method has a `%_` of its own.
            let taken = earlier.is_some() || (symbol == "%_" && self.in_method());
            if taken && !free && !repeated && self.found.is_none() {
                let unwritten = earlier.is_some_and(|earlier| self.has_unwritten(&symbol, earlier));
                let symbol = symbol.trim_start_matches('\\').to_string();
                let place = group
                    .declared_at
                    .is_some()
                    .then(|| match earlier == Some(Declared::Implied) && !unwritten {
                        // The unit's own `$_`, `$/` or `$!`: already the first
                        // one repeats it.
                        true => self.place_in_statement(&symbol),
                        false => self.place_in_group(&symbol, group.declared_at.at),
                    })
                    .flatten();
                let at = match unwritten {
                    true => place,
                    false => place.map(|at| at + symbol.len() as u32),
                };
                let line = self.line_of(at);
                // `sub f { my ($a, $/) }` is only a worry.
                if unwritten && self.in_sub() {
                    if let Some(at) = at {
                        self.worries.push(RedeclarationWorry { symbol, line, at });
                    }
                    continue;
                }
                self.found = Some(ScopeDiagnostic::RedeclaredSymbol(symbol, line, at));
            }
        }
    }

    /// Checks the method `name` declared with `my` or `our` against a routine
    /// or a `&` variable its scope has already. A lexical one (`is_my`) is then
    /// recorded, a stub (`my method f {...}`) is not.
    // Cost: O(|name|).
    pub(super) fn check_redeclared_method(
        &mut self,
        name: &str,
        family: bool,
        is_my: bool,
        site: Option<SrcSpan>,
    ) {
        let Some(symbol) = symbol(&format!("&{name}"), false) else {
            return;
        };
        let kind = RoutineKind::of(family, false);
        self.refuse_imported_routine(&symbol, kind);
        let now = Declared::Routine { kind, site };
        let earlier = if is_my {
            self.declare_symbol(symbol, now)
        } else {
            let scope = self
                .scopes
                .iter()
                .rev()
                .find(|s| s.kind != super::ScopeKind::Header);
            scope.and_then(|scope| scope.symbols.get(symbol.as_str()).copied())
        };
        let joins =
            family && matches!(earlier, Some(Declared::Routine { kind, .. }) if kind.is_family());
        if earlier.is_some() && !joins && !self.repeats_declaration && self.found.is_none() {
            self.found = Some(ScopeDiagnostic::RedeclaredMethod(
                name.to_string(),
                self.line,
            ));
        }
    }

    /// Checks the lexical routine `name` against what its scope has already
    /// under that name, and records it: a `&` variable or parameter, or
    /// another routine that it may not stand beside.
    // Cost: O(|name|).
    pub(super) fn check_redeclared_routine(
        &mut self,
        name: &str,
        kind: RoutineKind,
        site: Option<SrcSpan>,
    ) {
        let Some(symbol) = symbol(&format!("&{name}"), false) else {
            return;
        };
        if site.is_some() {
            self.refuse_imported_routine(&symbol, kind);
        }
        let earlier = self.declare_symbol(symbol, Declared::Routine { kind, site });
        let refused = match earlier {
            Some(Declared::Implied | Declared::Variable(_)) => true,
            // The same declaration may be met twice: a `BEGIN` is beside its
            // replay.
            Some(Declared::Routine {
                kind: first,
                site: Some(at),
            }) => {
                !kind.may_follow(first)
                    && !self.repeats_declaration
                    && site.is_some_and(|site| site != at)
            }
            _ => false,
        };
        if refused && self.found.is_none() {
            self.found = Some(ScopeDiagnostic::RedeclaredRoutine(
                name.to_string(),
                self.line,
                site.map(|site| site.to),
            ));
        }
    }
}
