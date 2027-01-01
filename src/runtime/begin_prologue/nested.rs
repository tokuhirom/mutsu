//! Nested and value-form BEGIN in the unit prologue (ADR-0134, slice 2).
//!
//! A `BEGIN` written inside a routine, closure, loop or block runs once, while
//! the enclosing unit is being compiled. It does not wait for the enclosing
//! code to run, and it does not run again each time that code runs. A
//! value-form `BEGIN` (`my $v = BEGIN expr`) behaves the same way, and its
//! value is a constant of its site. This module moves each such effect into the
//! unit's prologue, at the position of the top-level statement that contains
//! it.
//!
//! The effect sees the lexicals of its enclosing scopes in their static state.
//! A unit-level lexical is shared directly, because the prologue runs in the
//! unit's frame. A lexical of an inner scope does not exist yet when the
//! prologue runs, so it gets a **static cell**, a unit-level slot that stands
//! for the lexical's static value:
//!
//! - The lifted body runs in a block that declares the inner name, initialized
//!   from the cell. After the body, the block copies the value back to the cell.
//! - The inner declaration moves to the head of its scope and starts from the
//!   cell on every entry. Its initializer, if any, stays at the declaration's
//!   position as an assignment.
//!
//! The resulting value per entry is what rakudo's pad clone gives. An `@`/`%`
//! lexical binds its cell rather than copying it, both in the lifted body and
//! at the head of its scope, so every entry shares the static pad's object as
//! on rakudo (#10333).
//!
//! A parameter of an enclosing routine or block is unbound at BEGIN time. The
//! body sees a fresh, empty declaration of that name, as it does on rakudo.
//! An `our` variable is re-declared in the body's block, which binds the same
//! package variable.
//!
//! A routine an enclosing inner scope declares ahead of the BEGIN does not
//! exist in the prologue either. The body gets a copy of each one it calls (see
//! [`routines`]). It also gets the scope's imports and pragmas, a copy of each
//! type or package of the scope it names (see [`decls`], [`pragmas`]), and
//! every operator code variable of the scope.
//!
//! A nested `use lib` is a BEGIN-time effect too, and is lifted the same way:
//! it moves from its position into the prologue, so it extends the repository
//! chain even when its scope never runs (#10481). One that cannot be lifted
//! stays in position and blocks its scope ([`pragmas`]).
//!
//! A BEGIN is not lifted in these cases, and keeps its pre-ADR handling:
//!
//! - an enclosing inner scope declares, ahead of it, a pragma it cannot repeat
//!   (see [`pragmas`]), or a routine the prologue cannot declare again (a
//!   redeclaring one, one with a computed name, a token, a method-level proto;
//!   see [`routines`]);
//! - it names a type or package of an inner scope that cannot be declared again
//!   unobservably (see [`decls`]; an inner variable typed by one names it too,
//!   and gets an untyped cell);
//! - it calls a routine that is neither one of the scope's nor a core one
//!   (which may evaluate a string where it was called from), or a pseudo-package
//!   qualified one (`MY::helper()`), in a scope that declares a routine or a
//!   type, since it cannot say which one it needs (a body that uses `EVAL` or a
//!   symbolic lookup gets every name of its scopes instead);
//! - it sits in a body that cannot give it what it reads (a role or a class
//!   declared in code that reads `self`, a `$?` variable or `$*PACKAGE`; see
//!   [`phasers`]). A `BEGIN` of a class or package body, or of one of its
//!   routines, is run at BEGIN time (#10328);
//! - it reads a name that resolves to nothing the unit declares (for example
//!   an EVAL's caller lexical);
//! - it reads a `state` or group-declared inner lexical, or a `constant` whose
//!   value the parse did not compute.

mod body_imports;
mod body_values;
mod cell_ast;
mod closed;
mod string_eval;
mod code_uses;
pub(super) use cell_ast::slot_read;
pub(super) use phasers::has_begin_value;
mod decl_regex;
mod decls;
mod detached;
mod enum_values;
mod default_argument;
mod lazy_vivify;
mod mentions;
mod own_terms;
mod params_frame;
mod phasers;
mod pragmas;
mod role_bodies;
mod routine_copy;
mod routines;
mod routine_order;
mod scan;
mod token_reads;
mod type_names;
pub(super) mod var_traits;
mod walk;
mod walk_stmt;

use super::package_phasers::Enclosing;
use crate::ast::{Expr, PhaserKind, Stmt};
use crate::ast_visit::NameKind;
pub(crate) use closed::{ClosedBegin, UnitReach, begin_body_core_names, closure_captures_any};
pub(crate) use routine_copy::closed_scope_token;
use cell_ast::{
    clone_decl_from_cell, decl_from_cell, read_var, renamed_static_decl, sigil_of, value_slot, untyped_cell_decl,
};
use decls::TypeDecl;
use routines::{Access, Dependencies, FrameBlock, Routine};
use scan::Scan;
use std::collections::{BTreeMap, HashSet};
use std::sync::atomic::AtomicU64;

static SLOT_COUNTER: AtomicU64 = AtomicU64::new(0);

/// A fresh slot name. Inside a module load that may be precompiled the number
/// comes from the load's content-addressed session, so the name is the same
/// in every process and the cached bytecode that refers to it stays valid.
pub(super) fn next_slot(prefix: &str) -> String {
    let n = crate::anon_names::next_id(crate::anon_names::AnonKind::BeginSlot, &SLOT_COUNTER);
    format!("{prefix}{n}")
}

/// The prologue contributions of the BEGINs nested in one top-level statement.
#[derive(Default)]
pub(super) struct Lifted {
    /// The static declarations of the cells and value slots. They head the
    /// prologue, so every effect can reach them.
    pub(super) decls: Vec<Stmt>,
    /// One statement-form `BEGIN` per lifted effect, in source order.
    pub(super) effects: Vec<Stmt>,
    /// The types with user traits declared in code.
    pub(super) traited_types: Vec<TraitedType>,
    /// The classes declared in code whose shells need variables of it.
    shell_scopes: Vec<role_bodies::ShellScope>,
    /// The `BEGIN`s lifted out of the routines of a package body, in source
    /// order. Each re-enters its package, so it follows the statement's own
    /// declaration in the prologue ([`phasers`]).
    pub(super) package_effects: Vec<Stmt>,
    /// One top-level `INIT` or `CHECK` per phaser lifted out of the statement
    /// being walked ([`phasers`]). They precede the statement; the caller
    /// takes them after each statement.
    pub(super) phasers: Vec<Stmt>,
    /// A lifted phaser re-enters a package, so the statement that declares it
    /// must be composed in the prologue.
    pub(super) needs_prologue: bool,
    /// A BEGIN-time effect could not be lifted. It keeps its pre-ADR handling,
    /// which runs it later than the prologue, so no later effect is lifted
    /// either: that would run it ahead of an effect that precedes it in the
    /// source.
    halted: bool,
}

/// A type with user traits, declared in code.
pub(super) struct TraitedType {
    /// How many [`Lifted::effects`] precede it.
    pub(super) effects_ahead: usize,
    pub(super) decl_id: u64,
    /// The effects hold its whole declaration, which takes the place of its
    /// shell.
    pub(super) declared_early: bool,
}

/// What a unit's top level tells the walk about one of its statements.
#[derive(Clone, Copy)]
pub(super) struct UnitContext {
    /// `strict` is off where the statement sits, by a `no strict` among the
    /// unit's top-level statements ahead of it.
    pub(super) strict_off: bool,
    /// The unit is the program of an `EVAL`.
    pub(super) is_eval: bool,
}

/// Lift every liftable BEGIN nested in `stmt`, a top-level statement of a
/// unit whose top-level lexical names are `unit_names`.
pub(super) fn lift_in_stmt<'a>(
    stmt: &mut Stmt,
    unit_names: &'a HashSet<String>,
    unit: UnitContext,
    lifted: &'a mut Lifted,
) {
    let mut walker = Walker {
        unit_names,
        unit,
        frames: Vec::new(),
        lifted,
        next_owner: "",
        begin_scope: 0,
        lifting_declaration: false,
        lifting_constant: false,
        in_package_block: false,
        line: None,
    };
    walker.walk_stmt(stmt, None);
}

struct Walker<'a> {
    unit_names: &'a HashSet<String>,
    unit: UnitContext,
    frames: Vec<Frame>,
    lifted: &'a mut Lifted,
    /// The owner type of the next scope `visit_stmts_mut` opens.
    next_owner: &'static str,
    /// The block id ([`Frame::scope_id`]) of the BEGIN being lifted, which its
    /// prologue effect keeps (#17515).
    begin_scope: u32,
    /// The body being lifted is a BEGIN-time *declaration* (an `augment`), not
    /// a `BEGIN` block: it joins the prologue as itself, so an error it raises
    /// is its own (`X::Augment::NoSuchType`), not `X::Comp::BeginTime`.
    lifting_declaration: bool,
    /// The initializer of a `constant` is being lifted: it may read a variable
    /// of the `EVAL`'s caller, by name.
    lifting_constant: bool,
    /// The statement being walked is a block or a conditional of a package
    /// body. Only its `BEGIN`s are lifted.
    in_package_block: bool,
    /// The line marker ahead of the current statement, which a lifted BEGIN
    /// keeps: an error it raises names that line.
    line: Option<Stmt>,
}

#[derive(Default)]
struct Frame {
    bindings: Vec<Binding>,
    /// A type, package, pragma, operator or other routine the prologue cannot
    /// reproduce was declared in this scope ahead of the current statement.
    blocked: bool,
    /// The imports and pragmas in this scope ahead of the current statement.
    /// A lifted BEGIN repeats them ([`decls`], [`pragmas`]).
    imports: Vec<Stmt>,
    /// What the repeated pragmas among `imports` must not precede in the
    /// lifted BEGIN's block ([`pragmas::Guard`]).
    pragma_guards: Vec<pragmas::Guard>,
    /// The types and packages declared in this scope ahead of the current
    /// statement ([`TypeDecl`]).
    types: Vec<TypeDecl>,
    /// The roles among them, with what their bodies need.
    role_bodies: Vec<role_bodies::RoleBody>,
    /// The plain routines declared in this scope ahead of the current
    /// statement. A lifted BEGIN that calls one gets its own copy
    /// ([`Routine`]).
    routines: Vec<Routine>,
    /// The names of the routines this scope's own statements declare, those
    /// below the current statement included.
    declared: HashSet<crate::symbol::Symbol>,
    /// Edits to this scope's statement list, applied once it has been walked.
    edits: Vec<(usize, Edit)>,
    /// Phasers prepended to this scope's statements once it has been walked.
    entry: Vec<Stmt>,
    /// The package this scope is the body of, when a lifted `INIT` or `CHECK`
    /// has to re-enter it ([`phasers`]).
    package: Option<Enclosing>,
    /// What that package's body declares, and the package's own name: a
    /// `BEGIN` that mentions none of it can run ahead of the declaration.
    /// `None` when that cannot be told (the body imports names).
    member_names: Option<HashSet<String>>,
    /// The scope is the body of a role, with the names of its type parameters.
    role: Option<Vec<String>>,
    /// The scope is the body of a type of the unit's level that may have user
    /// traits, which run before a `BEGIN` of the body does (#23411).
    traited: bool,
    /// The type of the code object whose body the scope is (`Sub`, `Method`,
    /// ...), as `Variable.block.^name` reports it; empty for a plain block.
    owner: &'static str,
    /// The id every BEGIN written directly in this scope carries
    /// (`Stmt::Phaser::scope`), assigned when the first one is met; 0 until then.
    scope_id: u32,
    /// The variables this scope refreshes from their cells at their first
    /// touch ([`lazy_vivify`], ADR-21236).
    lazy: Vec<lazy_vivify::LazyVar>,
}

struct Binding {
    name: String,
    kind: BindingKind,
}

enum BindingKind {
    /// A parameter, with the nominal type it was declared with.
    Param(Option<String>),
    /// An `our` declaration. Re-declaring it binds the same package variable.
    Our(Box<Stmt>),
    /// A `constant` whose value the declaration already holds: a lifted body
    /// declares it again, with the same value ([`constant_copy`]).
    Constant(Box<Stmt>),
    Local {
        index: usize,
        static_decl: Box<Stmt>,
        assign: Option<Box<Stmt>>,
        cell: Option<String>,
        /// A user variable trait the prologue applies to the cell
        /// ([`Walker::lift_var_traits`]).
        lifted_traits: bool,
    },
    Opaque,
    /// A `my` variable of a package body. The package's static store holds it,
    /// and a phaser run inside the package reaches it there ([`phasers`]).
    PackageLexical,
}

enum Edit {
    Remove,
    Replace(Box<Stmt>),
    /// Move the declaration to the head of its scope, starting from its cell.
    /// The initializer's assignment stays in place.
    Split {
        head: Box<Stmt>,
        assign: Option<Box<Stmt>>,
    },
}

/// The declaration of the constant `stmt` for a lifted body, lexical there: the
/// one in place still declares the package symbol and exports it. `None` when
/// `stmt` is no constant, or when its initializer would run code once more.
// Cost: O(n), n = size of the initializer (cloned).
fn constant_copy(stmt: &Stmt) -> Option<Stmt> {
    let Stmt::VarDecl {
        constant: Some(_),
        expr,
        custom_traits,
        where_constraint: None,
        ..
    } = stmt
    else {
        return None;
    };
    if !(expr.constant_literal().is_some() || cell_ast::is_slot_read(expr) || crate::compiler::is_plain_value(expr)) || custom_traits.iter().any(|(t, _)| !t.starts_with("__")) {
        return None;
    }
    let mut copy = stmt.clone();
    if let Stmt::VarDecl { is_our, is_export, export_tags, .. } = &mut copy {
        *is_our = false;
        *is_export = false;
        export_tags.clear();
    }
    Some(copy)
}

/// A fresh block id for the BEGINs of one scope (`Frame::scope_id`).
// Cost: O(1).
fn next_begin_scope_id() -> u32 {
    use std::sync::atomic::{AtomicU32, Ordering};
    static NEXT: AtomicU32 = AtomicU32::new(1);
    NEXT.fetch_add(1, Ordering::Relaxed)
}

impl Walker<'_> {
    /// The block id of the innermost scope, assigned on first use.
    // Cost: O(1).
    fn current_scope_id(&mut self) -> u32 {
        let Some(frame) = self.frames.last_mut() else {
            return 0;
        };
        if frame.scope_id == 0 {
            frame.scope_id = next_begin_scope_id();
        }
        frame.scope_id
    }

    fn current_frame(&mut self) -> &mut Frame {
        self.frames
            .last_mut()
            .expect("a statement list is being walked")
    }

    fn block_current_frame(&mut self) {
        if let Some(frame) = self.frames.last_mut() {
            frame.blocked = true;
        }
    }

    fn bind_opaque(&mut self, name: String) {
        if let Some(frame) = self.frames.last_mut() {
            frame.bindings.push(Binding {
                name,
                kind: BindingKind::Opaque,
            });
        }
    }

    fn bind_decl(&mut self, stmt: &Stmt, index: Option<usize>) {
        let Stmt::VarDecl {
            name,
            is_state,
            is_our,
            ..
        } = stmt
        else {
            return;
        };
        if self.frames.is_empty() {
            return;
        }
        let split = crate::runtime::phasers::split_var_decl(stmt);
        // An `our` of a role, or of a class or package declared in code, is
        // the type's package variable, which a lifted body declaring it at the
        // unit's level would not reach: a phaser that reads it stays in place
        // (#21019).
        let detached_our = *is_our
            && self
                .frames
                .last()
                .is_some_and(|f| f.role.is_some() && f.package.is_none());
        let kind = match (split, index) {
            _ if let Some(copy) = constant_copy(stmt) => BindingKind::Constant(Box::new(copy)),
            _ if detached_our => BindingKind::Opaque,
            (Some((static_decl, _)), _) if *is_our => BindingKind::Our(Box::new(static_decl)),
            // A `state` one gets a cell too: its head initializes it from
            // the cell once per clone of its block (ADR-21236).
            // One with an initializer stays opaque: the initializer must run
            // once per clone, which the split's in-place assignment does not.
            (Some((static_decl, assign)), Some(index)) if !*is_state || assign.is_none() => {
                BindingKind::Local {
                index,
                static_decl: Box::new(static_decl),
                assign: assign.map(Box::new),
                cell: None,
                lifted_traits: false,
            }
            }
            _ => BindingKind::Opaque,
        };
        let name = name.clone();
        self.current_frame().bindings.push(Binding { name, kind });
    }

    /// A `constant` initializer is a BEGIN-time effect. One the parse did not
    /// compute is lifted, so that it runs once, ahead of the program, and its
    /// value is there for every later one. One that cannot be lifted stays as
    /// it is and holds back no other effect.
    ///
    /// Three kinds stay in place unless they read a variable that a lifted
    /// BEGIN gave a static cell, which alone holds the value they must see: a
    /// name, which may be an alias of a type or of a container; a code object,
    /// which may call itself by the constant's name; and one that reads a
    /// sigilless variable of an inner scope, a name the lifted body lacks.
    // Cost: O(n * b), n = size of `expr`, b = bindings in scope.
    fn lift_constant_initializer(&mut self, expr: &mut Expr, name: &str) {
        if self.frames.is_empty() || expr.constant_literal().is_some() {
            return;
        }
        // A variable the initializer declares belongs to the scope around it,
        // and the constant aliases it there. An anonymous one is the
        // constant's alone: it is made once, and the slot holds its container.
        let sigil = |name: &str| name.chars().next().filter(|c| matches!(c, '@' | '%'));
        if let Some(own) = crate::compiler::Compiler::declared_source(expr)
            && (sigil(name).is_none() || sigil(name) == sigil(&own.name))
        {
            if !own.anonymous {
                return;
            }
            let read = crate::ast::temporize::variable_expr(&own.name);
            let body = vec![own.decl, Stmt::Expr(read)];
            let halted = self.lifted.halted;
            let slot = next_slot(crate::anon_names::BEGIN_VALUE_SLOT_PREFIX);
            self.lifting_constant = true;
            let lifted = self.lift(&body, Some(&slot), &PhaserKind::Begin);
            self.lifting_constant = false;
            if lifted {
                *expr = crate::compiler::Compiler::slot_of_declared_source(slot);
            } else {
                self.lifted.halted = halted;
            }
            return;
        }
        let body = [Stmt::Expr(expr.clone())];
        let stays = matches!(
            expr,
            Expr::BareWord(_) | Expr::Var(_) | Expr::ArrayVar(_) | Expr::HashVar(_)
        ) || crate::ast::scope_scan::is_code_object(expr)
            || self.reads_inner_term(&body);
        let reads_cell = || {
            Scan::of(&body).free().iter().any(|sym| {
                self.find_binding(sym.as_str(), None).is_some_and(|(f, b)| {
                    matches!(
                        self.frames[f].bindings[b].kind,
                        BindingKind::Local { cell: Some(_), .. }
                    )
                })
            })
        };
        if stays && !reads_cell() {
            return;
        }
        let halted = self.lifted.halted;
        let slot = next_slot(crate::anon_names::BEGIN_VALUE_SLOT_PREFIX);
        self.lifting_constant = true;
        let lifted = self.lift(&body, Some(&slot), &PhaserKind::Begin);
        self.lifting_constant = false;
        if lifted {
            *expr = slot_read(slot);
        } else {
            self.lifted.halted = halted;
        }
    }

    /// Whether `body` has a bare term or a call spelled like a variable of a
    /// scope around it, or a constant that a lifted body cannot declare again. A binding is recorded without its `$`, so
    /// a term spelled like a `$` variable answers yes too.
    // Cost: O(m * b), m = names `body` mentions, b = bindings in scope.
    fn reads_inner_term(&self, body: &[Stmt]) -> bool {
        mentions::Mentions::of(body).names.iter().any(|(name, kind)| {
            matches!(
                kind,
                NameKind::Term | NameKind::Call | NameKind::UserRoutineCall
            ) && self.find_binding(name, None).is_some_and(|(f, b)| {
                !matches!(self.frames[f].bindings[b].kind, BindingKind::Constant(_))
            })
        })
    }

    /// The unit-level scalar a BEGIN body's value is, when its last statement
    /// is a bare read of one: rakudo hands out the scalar's own container
    /// (its static lexpad entry), so the BEGIN's value sees every later
    /// assignment to it (ADR-19885). An inner lexical, which a lifted BEGIN
    /// reads through a static cell, keeps the copied value.
    // Cost: O(f + b), f = enclosing frames, b = their bindings.
    pub(super) fn begin_container_tail(&self, body: &[Stmt]) -> Option<String> {
        let Some(Stmt::Expr(Expr::Var(name))) = body.last() else {
            return None;
        };
        (crate::compiler::Compiler::is_plain_lexical_name(name)
            && self.find_binding(name, None).is_none()
            && self.unit_names.contains(name.as_str()))
        .then(|| name.clone())
    }

    /// Lift `body`, the body of a phaser of `kind`, out of the scopes around it
    /// when every name it reads can be supplied outside them. A `BEGIN` goes
    /// into the prologue. An `INIT` or `CHECK` goes into the unit's own
    /// sequence of those, and only when it reads something of an inner scope
    /// ([`phasers`]). With `slot`, the body's value is stored in that
    /// unit-level slot. Returns whether the body was lifted.
    fn lift(&mut self, body: &[Stmt], slot: Option<&str>, kind: &PhaserKind) -> bool {
        let begin = *kind == PhaserKind::Begin;
        // What one that ran at parse time left in a block of a package body is
        // bindings alone, with no effect an earlier `BEGIN` has to run before:
        // made when the block runs, they would replace what the unit stored.
        let halted = self.lifted.halted && !(self.in_package_block && is_bind_replay(body));
        if begin && halted || !begin && self.in_package_block {
            return false;
        }
        if !begin && !self.may_lift_phaser(body) {
            return false;
        }
        // A BEGIN written in a role or a class declared in code runs in the
        // prologue, where only what the unit's level can give it exists
        // (#10328). One that reads more keeps its old handling.
        if begin && self.innermost_package_frame().is_none() && !self.body_reaches_unit_level(body)
        {
            // One in the body of a role of the unit's top level runs when the
            // prologue declares the role, ahead of a later lifted one, so it
            // keeps none behind it (#21005).
            // One that only makes a routine does nothing a later one could see.
            self.lifted.halted |= !self.directly_in_unit_role() && !Self::makes_routine_only(body);
            return false;
        }
        // A blockless `BEGIN my %h = ...` declares into the enclosing scope,
        // which the lifted body's block would hide. Its body is that one
        // declaration; `BEGIN { my $x ... }` keeps its `my` to itself.
        let declares = matches!(body, [Stmt::VarDecl { .. } | crate::ast::sequence!(_)]);
        // The replay of one that ran at parse time declares the variable
        // holding a literal (`Stmt::ran_begin_replay`): it stays in its scope
        // and has no effect a later `BEGIN` must wait for (#20166).
        if begin && Self::is_declaration_replay(body) {
            return false;
        }
        // A placeholder makes the body an error (`X::Placeholder::Block`), which
        // the in-place path reports and the lifted body would not.
        let has_placeholder = !crate::ast::collect_unattached_placeholders(body).is_empty();
        let deps = if declares || has_placeholder || self.frames.iter().any(|f| f.blocked) {
            None
        } else {
            self.resolve_dependencies(body)
        };
        let mut blocks: BTreeMap<usize, FrameBlock> = BTreeMap::new();
        let deps = deps.filter(|deps| self.add_declarations(body, deps, &mut blocks).is_some());
        let Some(deps) = deps else {
            // A BEGIN that stays behind keeps every later one behind it. An
            // INIT or CHECK that does is independent of the rest.
            self.lifted.halted |= begin;
            return false;
        };
        // Outside a type declared in code, a phaser that reads nothing of an
        // inner scope already runs at the right time. Inside one it does not:
        // it runs when the code runs the declaration.
        if !begin && !self.in_detached_type() && !phasers::needs_scope(&deps, &blocks) {
            return false;
        }
        self.add_routines(&deps, &mut blocks);
        self.add_bindings(deps, &mut blocks);
        let mut inner = Vec::new();
        match slot {
            Some(slot) => {
                self.lifted.decls.push(value_slot(slot));
                // A slot that takes a container is bound to it (`slot_value`
                // reads it back as the container).
                let op = if crate::runtime::phasers::ends_with_own_scalar(body) {
                    crate::ast::AssignOp::Bind
                } else {
                    crate::ast::AssignOp::Assign
                };
                inner.push(Stmt::Assign {
                    name: slot.to_string(),
                    expr: Expr::DoBlock {
                        body: body.to_vec(),
                        label: phasers::check_label(kind),
                        origin: crate::ast::DoBlockOrigin::Desugar,
                    },
                    op,
                    target_is_sigilless: false,
                });
            }
            None => inner.extend_from_slice(body),
        }
        let inner = vec![Stmt::Block(FrameBlock::nest(blocks, inner))];
        if begin {
            // A BEGIN written in a routine of a package re-enters the package,
            // so it runs once the package is declared: it follows the
            // declaration in the prologue (#10328).
            // So does one in a routine of a role with user traits.
            let after_traits = matches!(self.frames.as_slice(), [role, ..] if role.traited);
            self.lifted.needs_prologue |= after_traits;
            let in_package = after_traits || self.innermost_package_frame().is_some();
            let mut body = self.run_in_packages(inner);
            if !self.lifting_declaration {
                body.splice(0..0, self.line.clone());
            }
            let effects = if in_package {
                &mut self.lifted.package_effects
            } else {
                &mut self.lifted.effects
            };
            if self.lifting_declaration {
                effects.extend(body);
            } else {
                effects.push(Stmt::Phaser { spans: Default::default(),
                    kind: PhaserKind::Begin,
                    body,
                    condition: None,
                    end_index: None,
                    bare: false,
                    scope: self.begin_scope,
                });
            }
        } else {
            let body = self.run_in_packages(inner);
            self.lifted.phasers.push(Stmt::Phaser { spans: Default::default(),
                kind: kind.clone(),
                body,
                condition: None,
                end_index: None,
                bare: false,
                scope: 0,
            });
        }
        true
    }

    /// Whether running `body` only makes the code object of one routine
    /// literal (`BEGIN method () { ... }`).
    // Cost: O(n), n = the statements of `body`.
    fn makes_routine_only(body: &[Stmt]) -> bool {
        let mut runs = body.iter().filter(|stmt| !matches!(stmt, Stmt::SetLine(..)));
        matches!(
            (runs.next(), runs.next()),
            (
                Some(Stmt::Expr(
                    Expr::AnonSub { .. } | Expr::AnonSubParams { .. } | Expr::Lambda { .. }
                )),
                None
            )
        )
    }

    /// Whether `body`, a blockless `BEGIN`'s, is one declaration of a
    /// variable holding a literal, with no trait: what a declaring `BEGIN`
    /// that ran at parse time leaves (`Stmt::ran_begin_replay`), or one the
    /// program wrote that has no effect but the declaration.
    // Cost: O(1).
    fn is_declaration_replay(body: &[Stmt]) -> bool {
        matches!(
            body,
            [Stmt::VarDecl {
                expr: Expr::Literal(_) | Expr::Host(_),
                custom_traits,
                where_constraint: None,
                is_dynamic: false,
                ..
            }] if custom_traits.is_empty()
        )
    }

    /// Give the lifted body each inner binding it reads: a copy of the
    /// parameter or `our` variable, or the lexical's static cell.
    fn add_bindings(&mut self, deps: Dependencies, blocks: &mut BTreeMap<usize, FrameBlock>) {
        for ((frame, binding), access) in deps.bindings {
            let block = blocks.entry(frame).or_default();
            match access {
                Access::CopyIn(decl) => block.copy_in.push(*decl),
                Access::Cell => {
                    let (decl, back) = self.cell_access(frame, binding);
                    block.copy_in.push(decl);
                    block.copy_out.push(back);
                }
            }
        }
    }

    /// The copy-in declaration and copy-out assignment for an inner lexical,
    /// allocating its static cell on first use. An `@`/`%` lexical binds its
    /// cell instead of copying it in (see [`decl_from_cell`]). One whose cell
    /// is untyped is still copied, since binding the untyped container would
    /// drop the variable's element type, and so is one with a trait.
    fn cell_access(&mut self, frame: usize, binding: usize) -> (Stmt, Stmt) {
        let name = self.frames[frame].bindings[binding].name.clone();
        let untyped = matches!(
            &self.frames[frame].bindings[binding].kind,
            BindingKind::Local { static_decl, .. } if self.cell_names_inner_type(static_decl)
        );
        // A declaration with a trait (`is default(...)`, or a user trait the
        // prologue applies to the cell) keeps the copy: those are applied
        // around the declaration's own store, which a bind does not go through.
        let has_trait = matches!(
            &self.frames[frame].bindings[binding].kind,
            BindingKind::Local { static_decl, lifted_traits, .. }
                if *lifted_traits
                    || matches!(&**static_decl, Stmt::VarDecl { custom_traits, .. }
                        if custom_traits.iter().any(|(t, _)| !t.starts_with("__")))
        );
        // The scope's head binds an `@`/`%` cell (#10333) and copies a
        // scalar one: each entry's Scalar is fresh, holding the static value.
        // The lifted body binds a scalar too, since the cell is the static
        // pad's own container, which a closure the body makes captures
        // (ADR-20690 option A).
        // A `state` one copies: its head runs once per clone of its block.
        let is_state = matches!(
            &self.frames[frame].bindings[binding].kind,
            BindingKind::Local { static_decl, .. }
                if matches!(&**static_decl, Stmt::VarDecl { is_state: true, .. })
        );
        // A scalar whose only trait is a literal `is default` binds its cell
        // in the lifted body like a plain one: the cell is declared with the
        // trait, so the container keeps its default, and a closure the body
        // makes (or a parse-time `BEGIN`'s replay hands over) is the cell's
        // (#21771). An `@`/`%` one does not split (`split_var_decl`).
        let default_only = matches!(
            &self.frames[frame].bindings[binding].kind,
            BindingKind::Local { static_decl, lifted_traits: false, .. }
                if matches!(&**static_decl, Stmt::VarDecl { custom_traits, .. }
                    if custom_traits
                        .iter()
                        .filter(|(t, _)| !t.starts_with("__"))
                        .all(|(t, arg)| crate::runtime::phasers::is_literal_default_trait(t, arg.as_ref())))
        );
        let bind = !untyped && !has_trait && !is_state && matches!(sigil_of(&name), "@" | "%");
        // A scalar whose only traits are user traits the prologue applies
        // binds its cell as well: the handler's `Variable.var` is then the
        // static cell, which a custom descriptor is bound onto and every entry
        // clones (ADR-20492 §5.3, §5.4).
        let user_traits_only = matches!(
            &self.frames[frame].bindings[binding].kind,
            BindingKind::Local { static_decl, lifted_traits: true, .. }
                if matches!(&**static_decl, Stmt::VarDecl { custom_traits, .. }
                    if custom_traits
                        .iter()
                        .filter(|(t, _)| !t.starts_with("__"))
                        .all(|(t, _)| crate::var_trait_lift::is_user_trait(t)))
        );
        let aggregate_user_traits =
            !untyped && user_traits_only && matches!(sigil_of(&name), "@" | "%");
        // A native variable holds its value, not a container to bind: the body
        // copies the cell's value in and back out.
        let native = matches!(
            &self.frames[frame].bindings[binding].kind,
            BindingKind::Local { static_decl, .. }
                if matches!(&**static_decl, Stmt::VarDecl { type_constraint: Some(tc), .. }
                    if crate::native_types::is_native_type_name(tc))
        );
        let body_bind = !untyped
            && !native
            && match sigil_of(&name) {
                "@" | "%" => !has_trait,
                "" => !has_trait || user_traits_only || default_only,
                _ => false,
            };
        let BindingKind::Local {
            index,
            static_decl,
            assign,
            cell,
            lifted_traits,
        } = &mut self.frames[frame].bindings[binding].kind
        else {
            unreachable!("only a Local binding gets a cell")
        };
        let cell_name = match cell {
            Some(cell_name) => cell_name.clone(),
            None => {
                let cell_name = format!("{}{}", sigil_of(&name), next_slot("__begin_cell_"));
                let mut cell_decl = renamed_static_decl(static_decl, &cell_name);
                if untyped {
                    cell_decl = untyped_cell_decl(cell_decl);
                }
                self.lifted.decls.push(cell_decl);
                let lazy = !untyped && lazy_vivify::is_lazy(&name, static_decl, assign.is_none());
                // An `@`/`%` a user trait changed at BEGIN time (a role mixed
                // in through `$v.var.VAR`) clones the static aggregate per
                // entry, as rakudo clones the static container with its type,
                // so each entry's container keeps the role (#21607).
                let mut head = if aggregate_user_traits {
                    clone_decl_from_cell(static_decl, &cell_name)
                } else if lazy && matches!(sigil_of(&name), "@" | "%") {
                    // A lazy `@`/`%` starts each entry with a fresh container
                    // of its type; its first touch may bind the cell
                    // (ADR-21236 amendment 2).
                    let mut fresh = (**static_decl).clone();
                    if let Stmt::VarDecl { marks, .. } = &mut fresh {
                        marks.begin_static = true;
                    }
                    fresh
                } else {
                    decl_from_cell(static_decl, &cell_name, bind)
                };
                // A scalar's fresh container takes the static cell's custom
                // descriptor too (ADR-20492 §5.4), and so does a `&`
                // variable's: it is a Scalar container in rakudo as well.
                if matches!(sigil_of(&name), "" | "&") && !bind {
                    head = Stmt::SyntheticBlock(vec![
                        head,
                        Stmt::VarTrait {
                            name: name.clone(),
                            op: crate::ast::VarTraitOp::CloneDescriptor {
                                from: cell_name.clone(),
                            },
                        },
                    ]);
                }
                if *lifted_traits {
                    head = crate::var_trait_lift::seeded_decl(&name, head);
                }
                // `opcode::is_plain_user_var_name` knows this prefix (#21916).
                let lazy_flag = lazy.then(|| next_slot("__begin_vivified_"));
                if let Some(flag) = &lazy_flag {
                    let seeded = lifted_traits.then_some((name.as_str(), cell_name.as_str()));
                    head = Stmt::SyntheticBlock(vec![head, lazy_vivify::flag_decl(flag, seeded)]);
                }
                let edit = if untyped {
                    // The declaration names a type of an inner scope, which
                    // the scope's head precedes, so it stays in place.
                    let mut stmts = vec![head];
                    stmts.extend(assign.take().map(|a| *a));
                    Edit::Replace(Box::new(Stmt::SyntheticBlock(stmts)))
                } else {
                    Edit::Split {
                        head: Box::new(head),
                        assign: assign.take(),
                    }
                };
                let index = *index;
                *cell = Some(cell_name.clone());
                self.frames[frame].edits.push((index, edit));
                if let Some(flag) = lazy_flag {
                    self.frames[frame].lazy.push(lazy_vivify::LazyVar {
                        name: name.clone(),
                        cell: cell_name.clone(),
                        flag,
                    });
                }
                cell_name
            }
        };
        let BindingKind::Local { static_decl, .. } = &self.frames[frame].bindings[binding].kind
        else {
            unreachable!()
        };
        // The lifted body's own declaration of a `state` one is a plain one:
        // the body runs once, against the cell.
        let mut body_decl = (**static_decl).clone();
        if let Stmt::VarDecl { is_state, .. } = &mut body_decl {
            *is_state = false;
        }
        let copy_in = decl_from_cell(&body_decl, &cell_name, body_bind);
        // A bound container still copies back: the body may have rebound the
        // name (a variable trait's `$v.var = …`), and then only an assignment
        // carries the new content into the cell. While the name is still
        // bound, the assignment is a no-op self-assignment.
        // A scalar binds back instead: a body that rebound the name (a
        // parse-time `BEGIN`'s replay, `$w := <container>`) hands the cell
        // that container, the static pad's (ADR-20690 option A).
        let scalar = body_bind && sigil_of(&name).is_empty();
        // An `@`/`%` a user trait ran on binds back too: the trait may have
        // mixed a role into the body's aggregate, which an assignment would
        // leave behind (#21607).
        // So does an `@`/`%` a parse-time `BEGIN`'s replay rebound
        // (`@w := <container>`): that container is the one a closure the
        // run made captured, the static pad's (ADR-21236).
        let aggregate_replay = body_bind && matches!(sigil_of(&name), "@" | "%");
        let copy_out = Stmt::Assign {
            name: cell_name.clone(),
            expr: read_var(&name),
            op: if scalar || aggregate_user_traits || aggregate_replay {
                crate::ast::AssignOp::Bind
            } else {
                crate::ast::AssignOp::Assign
            },
            target_is_sigilless: false,
        };
        // A `&` variable is a Scalar container too, but a `&` bind carries
        // the code object, not the container: the custom descriptor a user
        // trait hooked onto the body's container is handed to the cell
        // explicitly, for every entry's declaration to clone (#22061).
        let copy_out = if user_traits_only && sigil_of(&name) == "&" {
            Stmt::SyntheticBlock(vec![
                copy_out,
                Stmt::VarTrait {
                    name: cell_name,
                    op: crate::ast::VarTraitOp::CloneDescriptor { from: name.clone() },
                },
            ])
        } else {
            copy_out
        };
        (copy_in, copy_out)
    }
}

/// Whether `body` is what a `BEGIN` that ran at parse time leaves: bindings of
/// variables to their containers, then perhaps its value.
// Cost: O(s), s = statements of `body`.
fn is_bind_replay(body: &[Stmt]) -> bool {
    let binds = match body {
        [binds @ .., Stmt::Expr(Expr::Literal(_) | Expr::Host(_))] => binds,
        all => all,
    };
    Stmt::is_begin_bind_replay(binds)
}
