//! Preserve a declaration's `.=` initializer until the RakuAST boundary.

use super::{Expr, Stmt};
use crate::symbol::Symbol;

/// An untyped `.=` initializer reads its own container as the invocant;
/// the redeclaration check must not treat that as a premature self-read.
/// The `op` of the `Expr::CompoundAssign` marker an expression-position `.=`
/// declaration keeps as its initializer. It is not the dotty `.=` of
/// `$x .= meth` (a declaration may also be assigned one: `my $r = $x .= meth`).
pub const DECL_INITIALIZER_OP: &str = ".=decl";

/// The source spelling of `my [Type] $x .= method(...)`.
#[derive(Debug, Clone, Hash, serde::Serialize, serde::Deserialize)]
pub struct MethodAssignDecl {
    pub name: String,
    pub anonymous: bool,
    pub type_constraint: Option<String>,
    pub is_state: bool,
    pub is_our: bool,
    pub is_dynamic: bool,
    pub is_export: bool,
    pub export_tags: Vec<String>,
    pub custom_traits: Vec<(String, Option<Expr>)>,
    pub marks: super::var_marks::VarMarks,
    pub where_constraint: Option<Box<Expr>>,
    pub method: Symbol,
    /// A term as the method (`my $x .= &f`, `my $x .= $m`): the call's
    /// `name_expr`. `method` is then empty.
    pub callee: Option<Box<Expr>>,
    /// The method name was written quoted (`.= "name"(...)`, `.= "$m"(...)`):
    /// `callee` is then the name string, not a callable.
    pub quoted: bool,
    pub args: Vec<Expr>,
    /// A postfix chain after the call (`my $o .= $m.uc`), over the declared
    /// variable: it applies to the new value and is sunk, as in Rakudo.
    pub chain: Option<Box<Expr>>,
    /// A shaped array's dimensions (`my @c[2;2] .= new(...)`), kept for the
    /// source only: the call builds the container.
    pub shape: Option<Vec<Expr>>,
    pub is_v6c: bool,
}

/// The invocant a declaration's `.=` calls, shared by parsing and lowering.
pub fn invocant(name: &str, type_constraint: Option<&str>, is_v6c: bool) -> Expr {
    match type_constraint {
        Some(c) if name.starts_with('@') => {
            if crate::native_types::is_native_array_element_type(c) {
                Expr::BareWord(format!("array[{c}]"))
            } else {
                Expr::BareWord(format!("Array[{c}]"))
            }
        }
        // `my %h{Int} .= new(...)`: the keyed hash `Hash[Any,Int]`.
        Some(c) if name.starts_with('%') => match super::keyed_hash::split(c) {
            Some((value, key)) => Expr::BareWord(format!("Hash[{value},{key}]")),
            None => Expr::BareWord(format!("Hash[{c}]")),
        },
        Some(c) => {
            let target = if is_v6c {
                c
            } else {
                crate::type_smiley::constructed_type_name(c)
            };
            Expr::BareWord(target.to_string())
        }
        None => match name.chars().next() {
            Some('@') => Expr::ArrayVar(name[1..].to_string()),
            Some('%') => Expr::HashVar(name[1..].to_string()),
            Some('$') => Expr::Var(name[1..].to_string()),
            _ => Expr::Var(name.to_string()),
        },
    }
}

/// Whether an untyped `.=` declaration is lowered as "declare, then call on
/// the declared container". Its invocant is the fresh variable (an `Any`, an
/// empty Array/Hash, or an `is default(...)` value), never a same-named outer
/// binding, so the call has to run after the new lexical is bound.
///
/// `state` keeps the single-initializer form (it initializes once), and so do
/// `our`, a dynamic, a shaped and a typed declaration, whose invocant is not
/// a lexical a later statement could reach by name.
fn declares_before_call(form: &MethodAssignDecl) -> bool {
    form.type_constraint.is_none()
        && form.shape.is_none()
        && !form.is_state
        && !form.is_our
        && !form.is_dynamic
        && !form.name.starts_with('&')
        && !form.name.contains(['*', '?', '!', '.', '^', ':'])
}

/// The value a fresh untyped declaration of `name` starts with, as the parser
/// spells it for a declaration without an initializer.
fn fresh_container(name: &str) -> Expr {
    match name.chars().next() {
        Some('@') => Expr::Literal(crate::ast::Literal::empty_array()),
        Some('%') => Expr::Hash(Vec::new(), super::HashSpelling::Composer),
        _ => Expr::Literal(crate::ast::Literal::NIL),
    }
}

/// Compile-oriented declaration, with the source form removed.
pub fn expanded_declaration(form: &MethodAssignDecl) -> Vec<Stmt> {
    let target = invocant(&form.name, form.type_constraint.as_deref(), form.is_v6c);
    let call = method_call(form, target.clone());
    if declares_before_call(form) {
        // `my $x .= m(...)` is `my $x; $x = $x.m(...)`: the name in the
        // call reads the slot the declaration just bound (#13273).
        return vec![
            Stmt::VarDecl {
                marks: form.marks.clone(),
                anonymous: form.anonymous,
                name: form.name.clone(),
                expr: fresh_container(&form.name),
                type_constraint: None,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                is_export: form.is_export,
                export_tags: form.export_tags.clone(),
                custom_traits: form.custom_traits.clone(),
                has_initializer: false,
                constant: None,
                bind: None,
                where_constraint: form.where_constraint.clone(),
            },
            Stmt::Assign {
                name: form.name.clone(),
                expr: call,
                op: super::AssignOp::Assign,
                target_is_sigilless: false,
            },
        ];
    }
    vec![single_declaration(form, target, call)]
}

/// The one-statement declaration `my T $x = T.method(...)` a `.=` in
/// expression position is, with its call as the initializer.
fn single_declaration(form: &MethodAssignDecl, target: Expr, call: Expr) -> Stmt {
    let mut marks = form.marks.clone();
    marks.method_assign_decl = !matches!(target, Expr::BareWord(_));
    let has_initializer = matches!(target, Expr::BareWord(_)) && form.shape.is_none();
    Stmt::VarDecl {
        marks,
        anonymous: form.anonymous,
        name: form.name.clone(),
        expr: call,
        type_constraint: form.type_constraint.clone(),
        is_state: form.is_state,
        is_our: form.is_our,
        is_dynamic: form.is_dynamic,
        is_export: form.is_export,
        export_tags: form.export_tags.clone(),
        custom_traits: form.custom_traits.clone(),
        has_initializer,
        constant: None,
        bind: None,
        where_constraint: form.where_constraint.clone(),
    }
}

/// The declaration of `form` in expression position (`(my Int $x .= new)`):
/// one `VarDecl` whose initializer keeps the `.=` spelling in the transparent
/// dotty marker, as the parser builds it. `None` for a shaped declaration or one
/// with a postfix chain, which stay statements.
// Cost: O(n), n = size of the call.
pub fn expression_declaration(form: &MethodAssignDecl) -> Option<Stmt> {
    if form.shape.is_some() || form.chain.is_some() {
        return None;
    }
    let target = invocant(&form.name, form.type_constraint.as_deref(), form.is_v6c);
    let call = method_call(form, target.clone());
    let Stmt::VarDecl {
        marks,
        anonymous,
        name,
        expr,
        type_constraint,
        is_state,
        is_our,
        is_dynamic,
        is_export,
        export_tags,
        custom_traits,
        has_initializer,
        constant: _,
        bind: _,
        where_constraint,
    } = single_declaration(form, target.clone(), call)
    else {
        return None;
    };
    Some(Stmt::VarDecl {
        marks,
        anonymous,
        name,
        expr: Expr::CompoundAssign {
            target: Box::new(target),
            op: DECL_INITIALIZER_OP.to_string(),
            rhs: Box::new(expr.clone()),
            expanded: Box::new(expr),
        },
        type_constraint,
        is_state,
        is_our,
        is_dynamic,
        is_export,
        export_tags,
        custom_traits,
        has_initializer,
        constant: None,
        bind: None,
        where_constraint,
    })
}

/// The `.=` call on `target`.
fn method_call(form: &MethodAssignDecl, target: Expr) -> Expr {
    match &form.callee {
        Some(callee) => Expr::DynamicMethodCall {
            target: Box::new(target),
            name_expr: callee.clone(),
            args: form.args.clone(),
            modifier: None,
            quoted: form.quoted,
        },
        None => Expr::MethodCall {
            target: Box::new(target),
            name: form.method,
            args: form.args.clone(),
            modifier: None,
            quoted: form.quoted,
            sugar: false,
        },
    }
}

/// The bytecode-ready expansion of a written `.=` declaration: the
/// declaration, then the postfix chain (if any). The one lowering of
/// `ParsedStmt::MethodAssignDecl`.
// Cost: O(n), n = size of the declaration and its call.
pub fn expand(form: MethodAssignDecl) -> Stmt {
    let mut stmts = expanded_declaration(&form);
    stmts.extend(form.chain.map(|chain| Stmt::Expr(*chain)));
    Stmt::MethodAssignGroup(stmts)
}
