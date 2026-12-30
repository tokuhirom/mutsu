//! Private method calls (`$x!meth`) that cannot be right, found when a unit has
//! been parsed: rakudo resolves the callee while it compiles the call.
//!
//! - Outside every class, role and grammar an unqualified call names no
//!   package: `X::Method::Private::Unqualified`.
//! - There, a qualified call (`$x!A::meth`) to a class of the unit that trusts
//!   nobody is `X::Method::Private::Permission`.
//! - In a class whose private methods its own text lists in full, a call to
//!   another name is `X::Method::NotFound`. A class that composes a role, that
//!   a `BEGIN` or a trait may add to, or that the unit augments is left to the
//!   check at its registration.
//! - In a role the class that composes it may supply the method.
//!
//! The walk over the unit costs nothing to a unit without such calls: the
//! parser notes each one it reads ([`note`]), which also gives the place of an
//! error.

use std::cell::RefCell;
use std::collections::{HashMap, HashSet};

use super::parse_result::PError;
use super::primary::source_offset;
use crate::ast::compile_error::{CompileError, ErrAttr, ErrAttrs};
use crate::ast::{Expr, LitView, PhaserKind, SrcSpan, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt, walk_stmts};
use crate::lvalue_call::LvalueCallForm;
use crate::symbol::Symbol;
use crate::word_wrap::naive_word_wrap;

/// The private calls the parse in progress has read.
#[derive(Default)]
struct Notes {
    /// The offset of each name behind its `!`; those of abandoned
    /// alternatives too.
    calls: Vec<(u32, Symbol)>,
    /// A parse nested in this one (an interpolated block) read some.
    nested: bool,
}

thread_local! {
    static NOTES: RefCell<Notes> = RefCell::new(Notes::default());
}

/// The notes of one parse; the enclosing parse's come back when it is dropped.
pub(super) struct Recording {
    outer: Option<Notes>,
}

/// Starts the notes of a parse.
// Cost: O(1).
pub(super) fn begin() -> Recording {
    Recording {
        outer: Some(NOTES.take()),
    }
}

impl Drop for Recording {
    // Cost: O(c), c = calls noted by the parse that ends.
    fn drop(&mut self) {
        let inner = NOTES.take();
        let mut outer = self.outer.take().unwrap_or_default();
        outer.nested |= inner.nested || !inner.calls.is_empty();
        NOTES.set(outer);
    }
}

/// Notes the call of the private method `name`, written at the start of `at`.
// Cost: O(h), h = leaked heredoc regions, as `source_offset`.
pub(super) fn note(at: &str, name: Symbol) {
    let offset = source_offset(at).and_then(|offset| u32::try_from(offset).ok());
    NOTES.with_borrow_mut(|notes| match offset {
        Some(offset) => notes.calls.push((offset, name)),
        None => notes.nested = true,
    });
}

/// What is known of a class of the unit.
struct ClassInfo {
    /// The names of its private methods.
    private: HashSet<Symbol>,
    /// The names of its public methods and accessors.
    public: Vec<Symbol>,
    parents: Vec<String>,
    /// Its text lists every private method it has.
    closed: bool,
    trusts: bool,
}

/// The package a statement is in.
#[derive(Clone)]
enum Home {
    /// The mainline, a `module` or a `package`.
    Open,
    Class(Symbol),
    Role,
}

/// A call that cannot be right.
enum Fault {
    Unqualified,
    Permission {
        owner: Symbol,
    },
    /// `typename` is the class's full name.
    NotFound {
        class: Symbol,
        typename: String,
    },
}

/// The first private call of the unit `stmts`, parsed from `source`, that
/// rakudo refuses. `whole` says that the unit is not in a class that this parse
/// does not see, as a fragment or the code of an `EVAL` may be.
// Cost: O(1) for a unit without private calls, else O(n), n = size of the unit.
pub(super) fn refuse(source: &str, stmts: &[Stmt], whole: bool) -> Option<PError> {
    let any = NOTES.with_borrow(|notes| notes.nested || !notes.calls.is_empty());
    if !any {
        return None;
    }
    // A `BEGIN` that ran during the parse has left nothing in the tree, so the
    // text is asked.
    let changed = ["add_private_method", "add_role"]
        .iter()
        .any(|name| source.contains(name));
    let mut classes = Classes {
        changed,
        ..Classes::default()
    };
    walk_stmts(&mut classes, stmts);
    let mut walk = PrivateCalls {
        classes: &classes,
        home: if whole { Home::Open } else { Home::Role },
        path: Vec::new(),
        statement: SrcSpan::NONE,
        found: None,
    };
    walk_stmts(&mut walk, stmts);
    let (name, fault, statement) = walk.found?;
    let mut error = match fault {
        Fault::Unqualified => unqualified(name),
        Fault::Permission { owner } => permission(name, owner),
        Fault::NotFound { class, typename } => classes.not_found(name, class, typename),
    };
    let at = NOTES.with_borrow(|notes| {
        notes
            .calls
            .iter()
            .filter(|(at, noted)| *noted == name && statement.from <= *at && *at < statement.to)
            .map(|(at, _)| *at)
            .min()
    });
    // Without a place of its own the call is reported at its statement.
    let at = at.or((statement != SrcSpan::NONE).then_some(statement.from));
    error.remaining_len = at.map(|at| source.len().saturating_sub(at as usize));
    Some(error)
}

/// The classes of a unit, by their names as written.
#[derive(Default)]
struct Classes {
    by_name: HashMap<Symbol, ClassInfo>,
    /// The unit augments a class or changes one through its metaobject: no
    /// class of it is known in full.
    changed: bool,
}

impl Classes {
    /// `X::Method::NotFound` of the private method `name` of `class`.
    // Cost: O(m) plus the runtime's search for similar names, m = methods of
    // the class and of those it inherits from.
    fn not_found(&self, name: Symbol, class: Symbol, typename: String) -> PError {
        let mut public = Vec::new();
        let mut private = Vec::new();
        let mut seen = HashSet::new();
        let mut waiting = vec![class];
        while let Some(owner) = waiting.pop() {
            let Some(info) = self.by_name.get(&owner).filter(|_| seen.insert(owner)) else {
                continue;
            };
            public.extend(info.public.iter().map(|m| (m.resolve(), owner.resolve())));
            if owner == class {
                private.extend(info.private.iter().map(|m| m.resolve()));
            }
            waiting.extend(info.parents.iter().rev().map(|p| Symbol::intern(p)));
        }
        let method = name.resolve();
        let message =
            crate::parse_hooks::private_miss_message(&method, &typename, &private, &public)
                .unwrap_or_else(|| {
                    format!("No such private method '!{method}' for invocant of type '{typename}'")
                });
        let mut attrs = ErrAttrs::new();
        attrs.insert("method", ErrAttr::str(method));
        attrs.insert("typename", ErrAttr::str(typename));
        attrs.insert("private", ErrAttr::truth(true));
        fault("X::Method::NotFound", message, attrs)
    }
}

impl<'ast> Visit<'ast> for Classes {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        match stmt {
            Stmt::ClassDecl {
                name,
                name_expr,
                body,
                parents,
                does_parents,
                custom_traits,
                ..
            } => {
                let mut info = ClassInfo {
                    private: HashSet::new(),
                    public: Vec::new(),
                    parents: parents.clone(),
                    closed: name_expr.is_none()
                        && does_parents.is_empty()
                        && custom_traits.is_empty(),
                    trusts: false,
                };
                for member in body {
                    info.take_into_account(member);
                    let mut terms = MethodTerms::default();
                    crate::ast_visit::walk_stmts(&mut terms, std::slice::from_ref(member));
                    for method in terms.0 {
                        info.take_into_account(method);
                    }
                }
                // Two classes of one name in different scopes: neither is
                // known by the name.
                if self.by_name.contains_key(name) {
                    info.closed = false;
                }
                self.by_name.insert(*name, info);
            }
            Stmt::AugmentClass { .. } => self.changed = true,
            _ => {}
        }
        walk_stmt(self, stmt);
    }
}

impl ClassInfo {
    /// Takes the statement `stmt` of the class body into account.
    // Cost: O(1).
    fn take_into_account(&mut self, stmt: &Stmt) {
        if has_user_trait(stmt) {
            self.closed = false;
        }
        match stmt {
            Stmt::MethodDecl {
                name,
                name_expr,
                is_private,
                is_my,
                is_our,
                ..
            } => {
                if name_expr.is_some() {
                    self.closed = false;
                } else if *is_private {
                    self.private.insert(*name);
                } else if !*is_my && !*is_our && !name.as_str().starts_with('^') {
                    self.public.push(*name);
                }
            }
            Stmt::HasDecl {
                name,
                is_public: true,
                ..
            }
            | Stmt::TokenDecl { name, .. }
            | Stmt::RuleDecl { name, .. } => self.public.push(*name),
            Stmt::DoesDecl { .. }
            | Stmt::Phaser {
                kind: PhaserKind::Begin,
                ..
            } => self.closed = false,
            Stmt::TrustsDecl { .. } => self.trusts = true,
            _ => {}
        }
    }
}

/// The methods that expressions of a class body declare
/// (`my $m = method !p { }`).
#[derive(Default)]
struct MethodTerms<'ast>(Vec<&'ast Stmt>);

impl<'ast> Visit<'ast> for MethodTerms<'ast> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        // A nested type has methods of its own.
        if !matches!(
            stmt,
            Stmt::ClassDecl { .. }
                | Stmt::RoleDecl { .. }
                | Stmt::Package { .. }
                | Stmt::AugmentClass { .. }
        ) {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if let Expr::DoStmt(stmt) = expr
            && matches!(**stmt, Stmt::MethodDecl { .. })
        {
            self.0.push(stmt);
        }
        walk_expr(self, expr);
    }
}

/// Whether the class member `stmt` has a trait that a `trait_mod` of the program
/// or of a module handles. The handler may add private methods to the class, as
/// `is mooish` of `AttrX::Mooish` does.
// Cost: O(t), t = traits of the member.
fn has_user_trait(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::HasDecl { unknown_traits, .. } => !unknown_traits.is_empty(),
        Stmt::MethodDecl { custom_traits, .. }
        | Stmt::SubDecl { custom_traits, .. }
        | Stmt::TokenDecl { custom_traits, .. }
        | Stmt::RuleDecl { custom_traits, .. } => {
            // A core trait is kept as a `__` mark.
            custom_traits
                .iter()
                .any(|(name, _)| !name.starts_with("__"))
        }
        _ => false,
    }
}

/// The walk to the first call that cannot be right.
struct PrivateCalls<'a> {
    classes: &'a Classes,
    home: Home,
    /// The names of the packages around the current node.
    path: Vec<String>,
    /// The innermost statement around the current node.
    statement: SrcSpan,
    found: Option<(Symbol, Fault, SrcSpan)>,
}

impl PrivateCalls<'_> {
    /// Walks the package declaration `stmt`, named `name`, whose code is in
    /// `home`.
    fn package(&mut self, name: Symbol, home: Home, stmt: &Stmt) {
        let outer = std::mem::replace(&mut self.home, home);
        let name = name.resolve();
        // An anonymous class is in no package.
        let path = if crate::anon_names::anon_marker_display(&name).is_some() {
            vec![name]
        } else {
            let mut path = self.path.clone();
            path.push(name);
            path
        };
        let around = std::mem::replace(&mut self.path, path);
        walk_stmt(self, stmt);
        self.path = around;
        self.home = outer;
    }

    /// Judges the call of the private method `name`.
    // Cost: O(1).
    fn judge(&mut self, name: Symbol) {
        let owner = crate::qualified::split_qualified(name);
        let fault = match (&self.home, owner) {
            (Home::Open, None) => Fault::Unqualified,
            (Home::Open, Some((owner, _))) => match self.classes.by_name.get(&owner) {
                Some(info) if !info.trusts => Fault::Permission { owner },
                _ => return,
            },
            (Home::Class(class), None) => match self.classes.by_name.get(class) {
                Some(info)
                    if info.closed && !self.classes.changed && !info.private.contains(&name) =>
                {
                    Fault::NotFound {
                        class: *class,
                        typename: self.path.join("::"),
                    }
                }
                _ => return,
            },
            (Home::Class(_), Some(_)) | (Home::Role, _) => return,
        };
        self.found = Some((name, fault, self.statement));
    }
}

impl<'ast> Visit<'ast> for PrivateCalls<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if self.found.is_some() {
            return;
        }
        match stmt {
            Stmt::SetLine(_, span) => self.statement = *span,
            Stmt::ClassDecl { name, .. } => self.package(*name, Home::Class(*name), stmt),
            Stmt::RoleDecl { name, .. } | Stmt::AugmentClass { name, .. } => {
                self.package(*name, Home::Role, stmt);
            }
            Stmt::Package { name, .. } => self.package(*name, self.home.clone(), stmt),
            _ => walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found.is_some() {
            return;
        }
        let outer = self.statement;
        walk_expr(self, expr);
        self.statement = outer;
        if self.found.is_some() {
            return;
        }
        match expr {
            Expr::MethodCall {
                name,
                modifier: Some('!'),
                quoted: false,
                ..
            } => self.judge(*name),
            // `self!meth = 1`.
            Expr::LvalueCall {
                form: LvalueCallForm::AssignMethod,
                args,
            } => {
                if let Some(Expr::Literal(callee)) = args.get(1)
                    && let LitView::Str(callee) = callee.view()
                    && let Some(name) = callee.strip_prefix('!')
                {
                    self.judge(Symbol::intern(name));
                }
            }
            _ => {}
        }
    }
}

/// `X::Method::Private::Unqualified`: the call names no package.
fn unqualified(name: Symbol) -> PError {
    let name = name.resolve();
    let message = format!(
        "Calling private method '{name}' must be fully qualified with the package containing that private method."
    );
    let mut attrs = ErrAttrs::new();
    attrs.insert("method", ErrAttr::str(name));
    fault(
        "X::Method::Private::Unqualified",
        naive_word_wrap(&message, 72),
        attrs,
    )
}

/// `X::Method::Private::Permission`: `owner` does not trust the mainline.
fn permission(name: Symbol, owner: Symbol) -> PError {
    let name = name.resolve();
    let owner = owner.resolve();
    let method = name.rsplit("::").next().unwrap_or(&name).to_string();
    let message = format!(
        "Cannot call private method '{method}' on package '{owner}' because it does not trust the 'GLOBAL' package."
    );
    let mut attrs = ErrAttrs::new();
    attrs.insert("method", ErrAttr::str(method));
    attrs.insert("source-package", ErrAttr::str(owner));
    attrs.insert("calling-package", ErrAttr::str_from("GLOBAL"));
    fault(
        "X::Method::Private::Permission",
        naive_word_wrap(&message, 72),
        attrs,
    )
}

fn fault(class: &str, message: String, mut attrs: ErrAttrs) -> PError {
    attrs.insert("message", ErrAttr::str(message.clone()));
    let exception = CompileError::make_instance(Symbol::intern(class), attrs);
    PError::fatal_with_exception(message, Box::new(exception))
}
