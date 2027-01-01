//! The source form of a signature declaration, `my ($a, @b) = …`
//! (`ParsedStmt::SignatureDecl`, ADR-10723 Stage 2).

use super::{Expr, Stmt};

/// `my|our|state [TYPE] (VARS) [is default(EXPR)] [= RHS | := RHS]`.
#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub struct SignatureDecl {
    pub vars: Vec<SignatureVar>,
    /// The parameters, when the list needs the full signature syntax
    /// (`my (Pair $p (:$key)) := …`, `my (|c) := …`): `vars` then only names what
    /// they declare. Absent for a list `vars` describes on its own.
    #[serde(default)]
    pub params: Option<Vec<super::ParamDef>>,
    /// Source order and nesting of the flattened `vars` when a declaration
    /// contains a nested group. Absent for a flat declarator list.
    pub group_shape: Option<Vec<SignatureGroup>>,
    pub is_state: bool,
    pub is_our: bool,
    /// The declaration's type (`my Int ($a, $b)`), applying to every element
    /// that has none of its own.
    pub type_constraint: Option<String>,
    /// A group `is default(EXPR)` trait.
    pub group_default: Option<Expr>,
    /// A nested group (`my ($a, ($b, $c)) = …`), whose leaves `vars` holds
    /// flattened.
    pub has_nested_group: bool,
    /// The initializer, absent for a bare declaration.
    pub init: Option<SignatureInit>,
    /// Declaration traits written after the group (`our (%a, %b) is export`),
    /// applied to every declared variable.
    pub group_traits: GroupTraits,
    /// Where the group was written: a copy of the declaration has the same
    /// place, another declaration of its names does not.
    #[serde(default)]
    pub declared_at: super::var_marks::DeclSite,
}

/// The declaration traits a group carries for each of its variables.
#[derive(Debug, Clone, Default, Hash, serde::Serialize, serde::Deserialize)]
pub struct GroupTraits {
    /// `is export` / `is export(:TAGS)` (an `our` group only).
    pub is_export: bool,
    pub export_tags: Vec<String>,
    /// `is dynamic`.
    pub is_dynamic: bool,
    /// Every other `is NAME` / `is NAME(ARG)`, as a
    /// [`Stmt::VarDecl`]'s `custom_traits` holds them.
    #[serde(default)]
    pub custom: Vec<(String, Option<Expr>)>,
}

#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub enum SignatureGroup {
    Var(usize),
    /// `($b, $c)`.
    Group(Vec<SignatureGroup>),
    /// `[$b, $c]`.
    Array(Vec<SignatureGroup>),
    /// `$b ($c, $d)`: a variable whose value is destructured as well.
    Destructured(usize, Vec<SignatureGroup>),
}

impl SignatureGroup {
    /// The first variable declared in the element, in source order.
    // Cost: O(n), n = nodes before it.
    pub fn first_var(&self) -> Option<usize> {
        match self {
            SignatureGroup::Var(index) | SignatureGroup::Destructured(index, _) => Some(*index),
            SignatureGroup::Group(members) | SignatureGroup::Array(members) => {
                members.iter().find_map(SignatureGroup::first_var)
            }
        }
    }
}

/// Whether `name` is a staging temporary of a destructuring declaration, with
/// or without its sigil: `@__destructure_tmp__` for the whole right side, and
/// that name with a number for each nested group.
// Cost: O(1).
pub fn is_staging_name(name: &str) -> bool {
    name.strip_prefix(['@', '%'])
        .unwrap_or(name)
        .starts_with("__destructure_tmp__")
}

#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub struct SignatureInit {
    /// `:=` (or `::=`) rather than `=`.
    pub is_binding: bool,
    /// The right-hand side as written, before the expansion wraps it.
    pub rhs: Expr,
    /// `my ($a, $b) .= new`: a `.=` initializer, whose `rhs` is the method
    /// call (`Expr::MethodCall` on an empty target). rakudo does not support
    /// it yet and refuses it when the declaration is compiled.
    #[serde(default)]
    pub call_assign: bool,
}

/// One element of a declarator list.
#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub struct SignatureVar {
    /// Full variable name including sigil prefix for @/%/& (e.g. "@y", "x",
    /// "%h"); a `$` element carries no sigil.
    pub name: String,
    /// A slurpy element (`*@rest`).
    pub is_slurpy: bool,
    /// An optional element (`$x?`).
    pub is_optional: bool,
    /// A named element (`:@even`).
    pub is_named: bool,
    /// The element's own default (`$x = 5` inside the group).
    pub default: Option<Expr>,
    /// The element's own type (`Foo $d`).
    pub per_var_type_constraint: Option<String>,
    /// A `where` constraint (`$a where 2`).
    pub where_constraint: Option<Expr>,
    /// A sigilless element (`\c`).
    pub sigilless: bool,
    /// A literal match element (`"foo"`).
    pub literal_value: Option<Expr>,
    /// A parameter trait written on the element (`$a is rw`): the declarator
    /// list is a signature, so `is rw` / `is raw` / `is copy` / `is readonly`
    /// decide how a `:=` bind treats the element.
    pub param_trait: Option<ParamTrait>,
    /// `$a is default(1)`: the element's container default, as the variable
    /// trait gives it to `my $a is default(1)`.
    #[serde(default)]
    pub container_default: Option<Expr>,
    /// The block of `will complain`, written on the element or on the whole
    /// group (which is applied last, so it wins).
    #[serde(default)]
    pub complaint: Option<Expr>,
}

impl SignatureVar {
    /// The type of what the variable holds, `group` being the type written
    /// before the list. A type on a `&` variable is the one its routine
    /// returns: `my (Int &f)` holds a `Callable[Int]`, as `my Int &f` does.
    // Cost: O(n), n = length of the type.
    pub(crate) fn held_type(&self, group: Option<&str>) -> Option<String> {
        let written = self.per_var_type_constraint.as_deref().or(group)?;
        Some(if self.name.starts_with('&') {
            format!("Callable[{written}]")
        } else {
            written.to_string()
        })
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
pub enum ParamTrait {
    Rw,
    Raw,
    Copy,
    Readonly,
}

impl SignatureVar {
    /// A plain element named by its full spelling (`$a`, `@b`).
    pub fn plain(spelling: &str) -> Self {
        let name = spelling.strip_prefix('$').unwrap_or(spelling).to_string();
        SignatureVar {
            name,
            is_slurpy: false,
            is_optional: false,
            is_named: false,
            default: None,
            per_var_type_constraint: None,
            where_constraint: None,
            sigilless: false,
            literal_value: None,
            param_trait: None,
            container_default: None,
            complaint: None,
        }
    }

    /// The element's source spelling, with its sigil (`$a`, `@b`).
    pub fn spelling(&self) -> String {
        if self.name.starts_with(['@', '%', '&']) {
            self.name.clone()
        } else {
            format!("${}", self.name)
        }
    }
}

/// The list of plain declarations `decls` ([`Stmt::GroupDecl`]): the bare
/// group declaration `my ($a, @b);`, or the comma list `my $a = 1, my $b = 2`
/// when every item expanded to one plain declaration. The one producer of the
/// variant; `my ()` is the empty one. Anything else (an item whose expansion
/// has more statements) stays a plain sequence.
// Cost: O(d), d = `decls`.
pub fn group_declaration(decls: Vec<Stmt>) -> Stmt {
    if decls.iter().all(|s| matches!(s, Stmt::VarDecl { .. })) {
        Stmt::GroupDecl(decls)
    } else {
        Stmt::SyntheticBlock(decls)
    }
}

/// The expression that reads the variable declared as `name` (`x` for `$x`,
/// `@a`, `%h`, `&f`).
// Cost: O(n), n = the length of `name`.
pub fn declared_var_read(name: &str) -> Expr {
    if let Some(n) = name.strip_prefix('@') {
        Expr::ArrayVar(n.to_string())
    } else if let Some(n) = name.strip_prefix('%') {
        Expr::HashVar(n.to_string())
    } else if let Some(n) = name.strip_prefix('&') {
        Expr::CodeVar(n.to_string())
    } else {
        Expr::Var(name.trim_start_matches('$').to_string())
    }
}

/// Whether `expr` is [`declared_var_read`] of `name`.
// Cost: O(n), n = the length of `name`.
pub fn reads_declared(expr: &Expr, name: &str) -> bool {
    match (expr, declared_var_read(name)) {
        (Expr::Var(a), Expr::Var(b))
        | (Expr::ArrayVar(a), Expr::ArrayVar(b))
        | (Expr::HashVar(a), Expr::HashVar(b))
        | (Expr::CodeVar(a), Expr::CodeVar(b)) => *a == b,
        _ => false,
    }
}

/// The value the lowered declaration `stmt` has as an item of a comma list
/// (`my ($x, $y), 5` is `(($x, $y), 5)`): a read of its variable, or the list
/// of its variables for a group. `None` for a statement that declares no
/// variable.
// Cost: O(n), n = size of the result.
fn declaration_value(stmt: &Stmt) -> Option<Expr> {
    let read = |stmt: &Stmt| match stmt {
        // `my \s = 7` declares a term.
        Stmt::VarDecl { name, marks, .. } if marks.sigilless_decl => {
            Some(Expr::BareWord(name.clone()))
        }
        Stmt::VarDecl { name, .. } => Some(declared_var_read(name)),
        _ => None,
    };
    match stmt {
        // The parser builds a group of plain declarations only.
        Stmt::GroupDecl(decls) => decls
            .iter()
            .map(read)
            .collect::<Option<Vec<_>>>()
            .map(Expr::ArrayLiteral),
        // The expansion ends in the list of its targets.
        Stmt::DestructureGroup(parts) => match parts.last() {
            Some(Stmt::Expr(list)) => Some(list.clone()),
            _ => None,
        },
        other => match other {
            crate::ast::sequence!(parts) => parts.iter().find_map(read),
            _ => read(other),
        },
    }
}

/// The comma list `items`: lowered declarations, then the expressions after
/// them (`my $x = 1, my @y, 5`). The declarations run in the enclosing scope
/// and the sequence ends in the list of all items, which is its value.
// Cost: O(n), n = size of `items`.
pub fn comma_list(items: Vec<Stmt>) -> Stmt {
    if items.iter().all(|s| matches!(s, Stmt::VarDecl { .. })) {
        return group_declaration(items);
    }
    let leading = items
        .iter()
        .take_while(|s| !matches!(s, Stmt::Expr(_)))
        .count();
    let values: Option<Vec<Expr>> = items[..leading].iter().map(declaration_value).collect();
    let only_values_follow = items[leading..].iter().all(|s| matches!(s, Stmt::Expr(_)));
    let mut expanded = Vec::with_capacity(items.len() + 1);
    let mut list = values.filter(|_| only_values_follow);
    for item in items {
        match (item, &mut list) {
            (Stmt::Expr(value), Some(list)) => list.push(value),
            (crate::ast::sequence!(parts), _) => expanded.extend(parts),
            (other, _) => expanded.push(other),
        }
    }
    expanded.extend(list.map(|list| Stmt::Expr(Expr::ArrayLiteral(list))));
    Stmt::SyntheticBlock(expanded)
}

/// The plain declarations `stmt` makes one by one in the enclosing scope, as
/// a pass that splits a declaration's static half from its run-time half, or
/// lists the declared variables, reads them: a [`Stmt::GroupDecl`]'s members,
/// the declaration of a [`Stmt::TermDeclGroup`] (`my \x = …`), or that of a
/// [`Stmt::MethodAssignGroup`] that is one declaration (`my T $x .= m`).
// Cost: O(1).
pub fn declared_one_by_one(stmt: &Stmt) -> Option<&[Stmt]> {
    match stmt {
        Stmt::GroupDecl(decls) | Stmt::TermDeclGroup(decls) => Some(decls),
        Stmt::MethodAssignGroup(inner) if declared_one_by_one_slice(inner) => Some(inner),
        _ => None,
    }
}

/// [`declared_one_by_one`], taking the declarations out of `stmt` (left an
/// empty sequence); `None`, with `stmt` untouched, when it is not such a
/// statement.
// Cost: O(1).
pub fn take_declared_one_by_one(stmt: &mut Stmt) -> Option<Vec<Stmt>> {
    match stmt {
        Stmt::GroupDecl(decls) | Stmt::TermDeclGroup(decls) => Some(std::mem::take(decls)),
        Stmt::MethodAssignGroup(inner) if declared_one_by_one_slice(inner) => {
            Some(std::mem::take(inner))
        }
        _ => None,
    }
}

fn declared_one_by_one_slice(inner: &[Stmt]) -> bool {
    matches!(inner, [Stmt::VarDecl { .. }])
}

/// The statements of the scope `stmts` makes up, with every
/// [`Stmt::SyntheticBlock`] opened up into the statements it holds, as a
/// pass that collects the scope's own declarations reads them. A synthetic
/// block is a parser desugaring, not a scope: `my T $x .= new;` and
/// `my ($a, $b) = ...;` declare in the enclosing scope.
// Cost: O(n), n = `stmts` plus the statements nested in their synthetic
// blocks.
pub fn scope_statements(stmts: &[Stmt]) -> Vec<&Stmt> {
    struct ScopeStatements<'ast>(Vec<&'ast Stmt>);
    impl<'ast> crate::ast_visit::Visit<'ast> for ScopeStatements<'ast> {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            if matches!(stmt, crate::ast::sequence!(_)) {
                crate::ast_visit::walk_stmt(self, stmt);
            } else {
                self.0.push(stmt);
            }
        }
    }
    let mut collector = ScopeStatements(Vec::with_capacity(stmts.len()));
    crate::ast_visit::walk_stmts(&mut collector, stmts);
    collector.0
}

/// The destructuring declaration whose expansion is `stmts`
/// ([`Stmt::DestructureGroup`]): the predeclared targets, the staging
/// temporary (`@__destructure_tmp__` / `%__destructure_tmp__`, wrapped in a
/// bind group in binding mode), the per-target steps and the result list. The
/// one producer of the variant.
// Cost: O(1).
pub fn destructure_group(stmts: Vec<Stmt>) -> Stmt {
    Stmt::DestructureGroup(stmts)
}
