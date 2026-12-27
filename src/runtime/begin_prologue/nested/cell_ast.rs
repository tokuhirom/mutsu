//! The AST a lifted BEGIN is built from: the declarations of its cells and
//! value slots, and the reads of both (ADR-0134, slice 2).

use crate::ast::{Expr, Stmt};

pub(super) fn sigil_of(name: &str) -> &str {
    match name.as_bytes().first() {
        Some(b'@') => "@",
        Some(b'%') => "%",
        Some(b'&') => "&",
        _ => "",
    }
}

/// The expression reading variable `name` (in `VarDecl` naming).
pub(super) fn read_var(name: &str) -> Expr {
    match name.as_bytes().first() {
        Some(b'@') => Expr::ArrayVar(name[1..].to_string()),
        Some(b'%') => Expr::HashVar(name[1..].to_string()),
        Some(b'&') => Expr::CodeVar(name[1..].to_string()),
        _ => Expr::Var(name.to_string()),
    }
}

pub(super) fn static_scalar(name: &str) -> Stmt {
    Stmt::VarDecl { marks: Default::default(),
        anonymous: false,
        name: name.to_string(),
        expr: Expr::Literal(crate::ast::Literal::NIL),
        type_constraint: None,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: vec![],
        custom_traits: vec![],
        has_initializer: false,
        constant: None,
        bind: None,
        where_constraint: None,
    }
}

/// The unit-level scalar that keeps a lifted phaser's value: any value, so a
/// `Nil` stays one.
// Cost: O(n), n = length of `slot`.
pub(super) fn value_slot(slot: &str) -> Stmt {
    let mut decl = static_scalar(slot);
    if let Stmt::VarDecl { custom_traits, .. } = &mut decl {
        custom_traits.push((
            "default".to_string(),
            Some(Expr::Literal(crate::ast::Literal::NIL)),
        ));
    }
    decl
}

/// A fresh declaration of `name` as an unbound parameter looks at BEGIN time.
/// One declared with `type_constraint` repeats its nominal type, so it holds
/// what the parse-time path gives it (`Interpreter::param_begin_time_value`):
/// `Int` for `Int $p`, `Callable[Int]` for `Int &cb`, `Array[Int].new()` for
/// `Int @a` (#20808).
pub(super) fn unbound_decl(name: &str, type_constraint: Option<&str>) -> Stmt {
    let mut decl = static_scalar(name);
    if let Stmt::VarDecl {
        type_constraint: decl_type,
        ..
    } = &mut decl
    {
        *decl_type = type_constraint
            .map(|tc| tc.split(['(', '[']).next().unwrap_or(tc))
            // A scalar's static value is the type object, which a `:D`
            // constraint would reject; a container's constraint is its
            // element type, which an empty one leaves unchecked.
            .map(|tc| {
                if sigil_of(name).is_empty() {
                    crate::type_smiley::strip_type_smiley(tc)
                } else {
                    tc
                }
            })
            .filter(|tc| !tc.is_empty())
            // A code variable's constraint is the parameterized `Callable`,
            // as the parser spells `my Int &cb`.
            .map(|tc| {
                if sigil_of(name) == "&" {
                    format!("Callable[{tc}]")
                } else {
                    tc.to_string()
                }
            });
    }
    // A code variable stays a plain declaration: its static half would hold
    // the constraint's name as a type object, which a `:D` parameterization
    // (`Callable[Str:D]`) then rejects. The plain declaration already holds
    // the parameterized `Callable`.
    if sigil_of(name) == "&" {
        return decl;
    }
    crate::runtime::phasers::split_var_decl(&decl)
        .map(|(static_decl, _)| static_decl)
        .unwrap_or(decl)
}

/// The cell's own static declaration: the variable's, under the cell's name.
pub(super) fn renamed_static_decl(static_decl: &Stmt, cell_name: &str) -> Stmt {
    let mut decl = static_decl.clone();
    if let Stmt::VarDecl {
        name,
        type_constraint,
        is_export,
        is_state,
        export_tags,
        marks,
        has_initializer,
        bind: decl_bind,
        ..
    } = &mut decl
    {
        *name = cell_name.to_string();
        // The cell of a `state` variable is a plain unit-level one.
        *is_state = false;
        *is_export = false;
        export_tags.clear();
        *has_initializer = false;
        *decl_bind = None;
        // A `:D` variable's cell holds its type object until the run-time
        // assignment, which the constraint rejects. The cell is storage only;
        // the variable itself keeps the constraint.
        if marks.begin_static_definite {
            marks.begin_static_definite = false;
            *type_constraint = None;
        }
    }
    decl
}

/// A cell for a variable whose type constraint names a type of an inner scope
/// (`my K $v`), which does not exist at the unit's level where the cell is
/// declared. The cell drops the constraint (and any `where`). A scalar cell
/// defaults to `Nil` (`is default(Nil)`), so a cell nothing has stored into
/// hands the variable `Nil`, which resets it to its own default, the type
/// object, as the typed cell would have.
pub(super) fn untyped_cell_decl(mut decl: Stmt) -> Stmt {
    if let Stmt::VarDecl {
        name,
        expr,
        type_constraint,
        where_constraint,
        custom_traits,
        marks,
        ..
    } = &mut decl
    {
        *type_constraint = None;
        *where_constraint = None;
        if sigil_of(name).is_empty() {
            *expr = Expr::Literal(crate::ast::Literal::NIL);
            marks.begin_static_definite = false;
            custom_traits.push((
                "default".to_string(),
                Some(Expr::Literal(crate::ast::Literal::NIL)),
            ));
        }
    }
    decl
}

/// The variable's declaration, initialized from its cell. A `:D` variable's
/// static state is its nominal type object, which an untyped cell
/// ([`untyped_cell_decl`]) does not hold until something is stored into it, so
/// it falls back to that.
///
/// With `bind`, the declaration binds the cell's container instead of copying
/// it (`my @a := @cell`). That is what an `@`/`%` lexical gets: rakudo's pad
/// clone hands every frame the static pad's own Array or Hash, so a BEGIN's
/// push and every run's push land in one object (#10333). A scalar is copied,
/// since its pad clone is a fresh Scalar holding the static value.
pub(super) fn decl_from_cell(static_decl: &Stmt, cell_name: &str, bind: bool) -> Stmt {
    let mut decl = static_decl.clone();
    if let Stmt::VarDecl {
        expr,
        marks,
        has_initializer,
        bind: decl_bind,
        ..
    } = &mut decl
    {
        *expr = if marks.begin_static_definite {
            Expr::Binary {
                left: Box::new(read_var(cell_name)),
                op: crate::token_kind::TokenKind::SlashSlash,
                right: Box::new(expr.clone()),
                form: crate::ast::BinaryForm::Infix,
            }
        } else {
            read_var(cell_name)
        };
        *decl_bind = None;
        *has_initializer = !bind;
        marks.begin_static = true;
    }
    if bind {
        // The same bookkeeping the parser wraps around `my @a := …`.
        crate::ast::bind_decl::expand(decl)
    } else {
        decl
    }
}

/// `my @a := @cell.clone` (or `%`): a declaration whose container is a clone
/// of its static cell's aggregate, keeping the aggregate's type and any role
/// a BEGIN-time trait mixed into it (#21607).
pub(super) fn clone_decl_from_cell(static_decl: &Stmt, cell_name: &str) -> Stmt {
    let mut decl = decl_from_cell(static_decl, cell_name, false);
    if let Stmt::VarDecl {
        expr,
        has_initializer,
        ..
    } = &mut decl
    {
        *expr = Expr::MethodCall {
            target: Box::new(std::mem::replace(expr, Expr::Literal(crate::ast::Literal::NIL))),
            name: crate::sym!("clone"),
            args: Vec::new(),
            modifier: None,
            quoted: false,
            sugar: false,
        };
        *has_initializer = false;
    }
    crate::ast::bind_decl::expand(decl)
}

/// Reads a value slot the way the BEGIN's own value would be read: the slot is
/// a scalar, so it is decontainerized (`$slot<>`). Otherwise
/// `my str @hex = BEGIN (^256)>>.fmt("%02x")` would assign one itemized list.
pub(in crate::runtime::begin_prologue) fn slot_read(slot: String) -> Expr {
    Expr::ZenSlice(Box::new(Expr::Var(slot)))
}

/// Whether `expr` reads the value slot of a lifted `BEGIN` ([`slot_read`]).
// Cost: O(1).
pub(super) fn is_slot_read(expr: &Expr) -> bool {
    matches!(expr, Expr::ZenSlice(slot)
        if matches!(&**slot, Expr::Var(name) if name.starts_with(crate::anon_names::BEGIN_VALUE_SLOT_PREFIX)))
}
