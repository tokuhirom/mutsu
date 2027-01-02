//! `method`s declared in a nested block of a package body, hoisted into the
//! package.
//!
//! A `method` declarator is has-scoped: wherever it lexically sits inside a
//! package body -- a bare block, a `do { }`, an `if` branch -- it installs the
//! method in that package, while the body still closes over the enclosing
//! block's lexicals. Data::Record uses exactly this to keep a helper `sub`
//! private to one method:
//!
//! ```raku
//! do { # hide this sub
//!     proto sub unrecord(Mu) is raw {*}
//!     multi sub unrecord(Mu \value) { value }
//!     method unrecord(::?CLASS:D: --> List:D) { @!record.map(&unrecord).List }
//! }
//! ```
//!
//! Package registration only installs methods that are direct statements of
//! the body, so [`hoist`] rewrites the body once it has parsed:
//!
//! - the declaration is appended to the package body as an ordinary method
//!   statement, carrying its `nested_capture_index` (a per-body index). Every registration pass then sees an ordinary method:
//!   the method table, `.^methods`, role requirements, return type,
//!   private/submethod/multi status and traits all come from the one path.
//!   Like rakudo, it is installed whether or not the block ever runs;
//! - in the block, the declaration is replaced by a
//!   [`Stmt::NestedMethodCapture`] with the same index. Its closure is an
//!   anonymous method with the declaration's signature and body, so the
//!   ordinary closure machinery computes what the body closes over; the
//!   package-body walk gives that capture to the hoisted method.
//!
//! The same holds for a `method` declared in a routine body or a closure
//! inside the package (`method ^find_method { multi method handler { } }`,
//! `-> { method pm { } }`): it is the package's, and closes over the
//! routine's or closure's latest run, whose marker re-files the capture.
//!
//! `my method` / `our method` are not has-scoped and are left alone, as is
//! anything inside a nested package declaration (it hoists its own body).

use crate::ast::{Expr, RoutineDeclarator, Stmt};
use crate::symbol::Symbol;

/// Hoist every has-scoped `method` declared in a nested block of the package
/// body `body` (see the module doc).
pub fn hoist(body: &mut Vec<Stmt>) {
    let mut hoister = Hoister {
        routines: Vec::new(),
        hoisted: Vec::new(),
        groups: Vec::new(),
        variables: Vec::new(),
    };
    // A `SyntheticBlock` is no scope: what it groups (a slang production and the
    // replay of its actions, ADR-17243) are package-body statements themselves.
    for stmt in crate::ast::scope_members_mut(body) {
        // A top-level statement is already a package-body statement; only
        // what is nested in it is scanned.
        if !owns_its_scope(stmt) {
            crate::ast_visit::walk_stmt_mut(&mut hoister, stmt);
        }
    }
    body.extend(hoister.hoisted);
}

/// The walk behind [`hoist`]. It reaches every statement list nested in a
/// package-body statement: a block, a control-flow branch, a routine body
/// (`multi method handler` inside `method ^find_method`, the
/// Object::Trampoline shape; rakudo installs `class C { sub f { method m { }
/// } }`'s `m` in `C` too) and a closure body (`-> { method pm { } }`, an
/// anonymous `sub`, `do`, `try`, `gather`, #10820). A method declared in a
/// routine or closure body closes over that body's latest run, which its
/// in-place [`Stmt::NestedMethodCapture`] marker re-files on every run.
struct Hoister {
    /// The `sub`s and `proto`s the statement lists enclosing the current one
    /// declare (inside the package body), which a method declared here
    /// closes over.
    routines: Vec<Symbol>,
    hoisted: Vec<Stmt>,
    /// One slot per statement list being walked: the index of the first
    /// method hoisted from it (see `Stmt::NestedMethodCapture::group`).
    groups: Vec<Option<u32>>,
    /// The variables the statement lists and pointy blocks enclosing the
    /// current one declare (inside the package body).
    variables: Vec<String>,
}

impl crate::ast_visit::VisitMut for Hoister {
    fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
        expand_lexical_accessors(body);
        let depth = self.routines.len();
        collect_block_routines(body, &mut self.routines);
        let variables = self.variables.len();
        collect_block_variables(body, &mut self.variables);
        self.groups.push(None);
        crate::ast_visit::walk_stmts_mut(self, body);
        self.groups.pop();
        self.routines.truncate(depth);
        self.variables.truncate(variables);
    }

    fn visit_expr_mut(&mut self, expr: &mut Expr) {
        // A named `method` in expression position (`has $.x = method m { }`)
        // has its own hoisting (#9474), which leaves an in-place copy behind;
        // only its body is scanned here.
        if let Expr::DoStmt(stmt) = expr
            && matches!(stmt.as_ref(), Stmt::MethodDecl { .. })
        {
            crate::ast_visit::walk_stmt_mut(self, stmt);
            return;
        }
        crate::ast_visit::walk_expr_mut(self, expr);
    }

    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        if owns_its_scope(stmt) || matches!(stmt, Stmt::NestedMethodCapture { .. }) {
            return;
        }
        if let Stmt::ProtoDecl {
            is_method: true, ..
        } = stmt
        {
            self.hoisted.push(marked_proto_copy(stmt));
        }
        if !is_has_scoped_method(stmt) {
            let depth = self.variables.len();
            match stmt {
                Stmt::For { param, params, .. } => {
                    self.variables
                        .extend(param.iter().chain(params.iter()).cloned());
                }
                Stmt::If { binding_var, .. } => self.variables.extend(binding_var.clone()),
                _ => {}
            }
            crate::ast_visit::walk_stmt_mut(self, stmt);
            self.variables.truncate(depth);
            return;
        }
        // Its own body may declare methods too (they belong to the same
        // package); rewrite it first so the capture closure and the hoisted
        // copy share the rewritten body.
        crate::ast_visit::walk_stmt_mut(self, stmt);
        let index = self.hoisted.len() as u32;
        let group = match self.groups.last_mut() {
            Some(slot) => *slot.get_or_insert(index),
            None => index,
        };
        let closure = capture_closure(stmt);
        let mut decl = std::mem::replace(
            stmt,
            Stmt::NestedMethodCapture {
                index,
                group,
                closure: Box::new(closure),
                routines: self.routines.clone(),
            },
        );
        if let Stmt::MethodDecl {
            nested_capture_index,
            nested_capture_names,
            nested_capture_subs,
            ..
        } = &mut decl
        {
            *nested_capture_index = Some(index);
            nested_capture_names.clone_from(&self.variables);
            // A variable of the same name is as near as the routine or nearer.
            let subs = self.routines.iter().filter(|name| {
                !name.as_str().starts_with(['&', crate::term_names::TERM_PREFIX])
                    && !self.routines.iter().any(|other| other.as_str().strip_prefix('&') == Some(name.as_str()))
            });
            *nested_capture_subs = subs.copied().collect();
        }
        self.hoisted.push(decl);
    }
}

/// Rewrite each `my $.x` of the nested statement list `body` into its
/// lexical and generated accessor method ([`super::lexical_accessor`]), so
/// the walk hoists the accessor like any other nested method.
// Cost: O(n), n = statements of `body`.
fn expand_lexical_accessors(body: &mut Vec<Stmt>) {
    if !body
        .iter()
        .any(|stmt| super::lexical_accessor::expand(stmt).is_some())
    {
        return;
    }
    let mut out = Vec::with_capacity(body.len() + 1);
    let last = body.len() - 1;
    for (index, stmt) in body.drain(..).enumerate() {
        match super::lexical_accessor::expand(&stmt) {
            Some([lexical, accessor]) => {
                let result = if index == last
                    && let Stmt::MethodDecl { body, .. } = &accessor
                {
                    body.first().cloned()
                } else {
                    None
                };
                out.push(lexical);
                out.push(accessor);
                // Installing the accessor has no value of its own. The
                // source declaration yields the lexical after initialization.
                out.extend(result);
            }
            None => out.push(stmt),
        }
    }
    *body = out;
}

/// A nested package declaration hoists its own body.
fn owns_its_scope(stmt: &Stmt) -> bool {
    // An `augment class Int { method m {...} }` inside a class body declares
    // `m` on `Int`, not on the enclosing class (Int::polydiv's `unit class`
    // augments the core `Int`).
    matches!(
        stmt,
        Stmt::ClassDecl { .. }
            | Stmt::RoleDecl { .. }
            | Stmt::Package { .. }
            | Stmt::AugmentClass { .. }
    )
}

/// A `proto method` in a nested block or routine body is has-scoped too, and
/// so is one used as a term (`my constant &proto-handler = proto method
/// handler(|) {*}`, Object::Trampoline): a copy is added to the package body
/// so the package-body walk installs it as the dispatcher of the `multi
/// method`s declared beside it. The declaration itself stays in place (its
/// in-place registration is a no-op for a method proto) and, as a term,
/// evaluates to that proto (`Compiler::compile_expr_do_stmt`). A proto's
/// `{*}` body closes over nothing worth capturing, so the copy carries no
/// capture index; it is marked `is_hoisted_copy` so [`unhoist`] can tell it from a proto written in the body.
fn marked_proto_copy(stmt: &Stmt) -> Stmt {
    let mut copy = stmt.clone();
    if let Stmt::ProtoDecl {
        is_hoisted_copy, ..
    } = &mut copy
    {
        *is_hoisted_copy = true;
    }
    copy
}

/// The names of the `sub`s and `proto`s `block` itself declares (a
/// `SyntheticBlock` shares its scope), its `&` variables with their sigil, and
/// the term keys of its constants, added to `out` once each.
fn collect_block_routines(block: &[Stmt], out: &mut Vec<Symbol>) {
    for stmt in crate::ast::scope_members(block) {
        match stmt {
            Stmt::SubDecl {
                name,
                name_expr: None,
                ..
            }
            | Stmt::ProtoDecl {
                name,
                is_method: false,
                ..
            } if !out.contains(name) => out.push(*name),
            // `my &f := { ... }`, `constant K = ...`.
            Stmt::VarDecl {
                name,
                is_our,
                constant,
                ..
            } => {
                if constant.is_some() && !name.starts_with(['$', '@', '%', '&']) {
                    out.push(Symbol::intern(&crate::term_names::term_key(name)));
                } else if name.starts_with('&') && !is_our {
                    let code = Symbol::intern(name);
                    if !out.contains(&code) {
                        out.push(code);
                    }
                }
            }
            _ => {}
        }
    }
}

/// The variables `block` itself declares or imports (a `SyntheticBlock` shares
/// its scope), added to `out`: a sigilless one under its term key.
// Cost: O(s + v), s = statements of `block`, v = variables its `use`s export.
fn collect_block_variables(block: &[Stmt], out: &mut Vec<String>) {
    for stmt in crate::ast::scope_members(block) {
        match stmt {
            Stmt::SubDecl {
                name,
                name_expr: None,
                ..
            } => out.push(format!("&{name}")),
            Stmt::VarDecl {
                name,
                is_our,
                marks,
                constant,
                ..
            } => {
                let constant = constant.is_some() && !name.starts_with(['$', '@', '%', '&']);
                if *is_our && !constant {
                    continue;
                }
                let term = marks.sigilless_decl || constant;
                out.push(match term {
                    true => crate::term_names::term_key(name),
                    false => name.clone(),
                });
            }
            Stmt::Use {
                module,
                tags,
                imports,
                ..
            } => {
                out.extend(
                    crate::parser::scanned_exported_vars(module)
                        .iter()
                        .flat_map(|vars| vars.iter())
                        .filter(|var| var.imported_by(tags))
                        .map(crate::parser::ExportedVar::export_key),
                );
                // An operator is looked up in the import sets.
                let routines = imports.iter().filter(|name| !name.contains(':'));
                out.extend(routines.map(|name| format!("&{name}")));
            }
            _ => {}
        }
    }
}

/// Whether `stmt` declares a method of its class, and no `my` or `our` routine.
fn is_has_scoped_method(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::MethodDecl {
            is_my: false,
            is_our: false,
            ..
        }
    )
}

/// An anonymous method over `decl`'s signature and body: building it where
/// the declaration stood captures what the body closes over. It is never
/// called.
fn capture_closure(decl: &Stmt) -> Expr {
    let Stmt::MethodDecl {
        params,
        param_defs,
        body,
        is_submethod,
        ..
    } = decl
    else {
        unreachable!("capture_closure expects a MethodDecl");
    };
    let declarator = if *is_submethod {
        RoutineDeclarator::Submethod
    } else {
        RoutineDeclarator::Method
    };
    // A method literal's invocant is its leading synthetic `self`; an
    // explicitly declared invocant is not an extra positional.
    // The explicit invocant's name (`method m ($class: |c)`) is the leading
    // parameter's, so the body's uses of it are not free variables.
    let mut invocant = crate::parser::invocant_param_def();
    let mut invocant_name = "self".to_string();
    for (name, pd) in params.iter().zip(param_defs.iter()) {
        if pd.is_invocant && !name.is_empty() {
            invocant_name = name.clone();
            invocant.name = pd.name.clone();
        }
    }
    let mut all_params = vec![invocant_name];
    let mut all_param_defs = vec![invocant];
    for (name, pd) in params.iter().zip(param_defs.iter()) {
        if pd.is_invocant {
            continue;
        }
        all_params.push(name.clone());
        all_param_defs.push(pd.clone());
    }
    Expr::AnonSubParams {
        params: all_params,
        param_defs: all_param_defs,
        return_type: None,
        body: body.clone(),
        is_rw: false,
        is_raw: false,
        custom_traits: Default::default(),
        is_whatever_code: false,
        declarator,
    }
}

/// Whether `stmt` is a declaration [`hoist`] appended to the package body.
fn was_hoisted(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::MethodDecl {
            nested_capture_index,
            ..
        } => nested_capture_index.is_some(),
        Stmt::ProtoDecl {
            is_hoisted_copy, ..
        } => *is_hoisted_copy,
        _ => false,
    }
}

/// The inverse of [`hoist`]: the package body as written. Each in-block
/// [`Stmt::NestedMethodCapture`] marker is replaced by the method declaration
/// it stood for, and the copies `hoist` appended are dropped. The RakuAST
/// reader renders a package from this form (rakudo's tree has the
/// declaration where it was written), and its lowering hoists again.
///
/// A body `hoist` left alone is the body as written already, and is borrowed:
/// a copy would move every term away from the slot its origin was recorded
/// at (`expr_origins::of`).
// Cost: O(s) when nothing was hoisted, s = statements of `body`; O(n)
// otherwise, n = size of the body.
pub fn unhoist(body: &[Stmt]) -> std::borrow::Cow<'_, [Stmt]> {
    if !body.iter().any(was_hoisted) {
        return std::borrow::Cow::Borrowed(body);
    }
    let mut methods: Vec<Option<Stmt>> = Vec::new();
    let mut written = Vec::with_capacity(body.len());
    for stmt in body {
        if !was_hoisted(stmt) {
            written.push(stmt.clone());
            continue;
        }
        let Stmt::MethodDecl {
            nested_capture_index: Some(index),
            ..
        } = stmt
        else {
            continue;
        };
        let mut decl = stmt.clone();
        if let Stmt::MethodDecl {
            nested_capture_index,
            nested_capture_names,
            nested_capture_subs,
            ..
        } = &mut decl
        {
            *nested_capture_index = None;
            nested_capture_names.clear();
            nested_capture_subs.clear();
        }
        let index = *index as usize;
        if methods.len() <= index {
            methods.resize(index + 1, None);
        }
        methods[index] = Some(decl);
    }
    struct Restore(Vec<Option<Stmt>>);
    impl crate::ast_visit::VisitMut for Restore {
        fn visit_stmts_mut(&mut self, body: &mut Vec<Stmt>) {
            crate::ast_visit::walk_stmts_mut(self, body);
            super::lexical_accessor::collapse(body);
        }

        fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
            if let Stmt::NestedMethodCapture { index, .. } = stmt
                && let Some(decl) = self.0.get_mut(*index as usize).and_then(Option::take)
            {
                *stmt = decl;
            }
            // A nested package's markers index its own hoisted list.
            if matches!(
                stmt,
                Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. } | Stmt::Package { .. }
            ) {
                return;
            }
            crate::ast_visit::walk_stmt_mut(self, stmt);
        }
    }
    let mut restore = Restore(methods);
    for stmt in &mut written {
        crate::ast_visit::VisitMut::visit_stmt_mut(&mut restore, stmt);
    }
    std::borrow::Cow::Owned(written)
}
