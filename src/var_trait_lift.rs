//! The statements a lifted user variable trait becomes (ADR-0134 §5,
//! ADR-12131, #12278): the BEGIN-time application over the variable's static
//! cell, the declaration's seeded static half and the replays of the phasers a
//! handler files through `Variable.block.add_phaser`.
//!
//! Built here, below the parser and the runtime, because both lift a
//! declaration: the parser when it runs the traits at parse time (#20166),
//! the BEGIN prologue when the parse left them.

use crate::ast::{Expr, PhaserKind, Stmt, VarTraitOp, VarTraitSite};
use std::sync::atomic::AtomicU64;

/// The block phasers a lifted declaration's scope gets, with the kind name
/// `Variable.block.add_phaser` files each under.
pub(crate) const REPLAYED_KINDS: [(PhaserKind, &str); 9] = [
    (PhaserKind::Enter, "ENTER"),
    (PhaserKind::Leave, "LEAVE"),
    (PhaserKind::Keep, "KEEP"),
    (PhaserKind::Undo, "UNDO"),
    (PhaserKind::First, "FIRST"),
    (PhaserKind::Next, "NEXT"),
    (PhaserKind::Last, "LAST"),
    (PhaserKind::Pre, "PRE"),
    (PhaserKind::Post, "POST"),
];

/// Traits the VM applies itself, or that mark the declaration for something
/// other than a `trait_mod:<is>` handler. They are never lifted.
const BUILTIN_VARIABLE_TRAITS: &[&str] = &[
    "default", "rw", "readonly", "required", "raw", "copy", "built", "dynamic", "export", "buf",
    "blob", "leaf", "nodal", "pure",
];

/// Whether `name` is a trait only a user `trait_mod:<is>` can claim.
pub(crate) fn is_user_trait(name: &str) -> bool {
    // An escaped `is __x` is a user trait whatever its first letter.
    name.starts_with(crate::ast::USER_TRAIT_ESCAPE)
        || (!name.starts_with("__")
            && name.starts_with(|c: char| c.is_ascii_lowercase())
            && !BUILTIN_VARIABLE_TRAITS.contains(&name))
}

/// Whether a declaration with these traits applies a user trait, which the
/// BEGIN prologue may lift.
// Cost: O(t), t = traits of the declaration.
pub(crate) fn applies_user_trait(custom_traits: &[(String, Option<Expr>)]) -> bool {
    custom_traits.iter().any(|(t, _)| is_user_trait(t))
}

/// The scalar declaration `stmt` and the user traits it applies, when the
/// BEGIN prologue can apply them ahead of the declaration.
/// The user traits a declaration applies, each with its argument.
pub(crate) type AppliedTraits = Vec<(String, Option<Expr>)>;

///
/// `allow_init` admits a declaration with an initializer (`my $x is foo = 1`):
/// the unit's prologue applies the traits over the static cell, and the
/// declaration's own split leaves the assignment at its position.
pub(crate) fn liftable_traits(stmt: &Stmt, allow_init: bool) -> Option<(String, AppliedTraits)> {
    let Stmt::VarDecl {
        name,
        is_state: false,
        is_export: false,
        custom_traits,
        has_initializer,
        constant: None,
        bind: None,
        where_constraint: None,
        ..
    } = stmt
    else {
        return None;
    };
    if *has_initializer && !allow_init {
        return None;
    }
    let applied: Vec<_> = custom_traits
        .iter()
        .filter(|(t, _)| !t.starts_with("__"))
        .cloned()
        .collect();
    if applied.is_empty() || !applied.iter().all(|(t, _)| is_user_trait(t)) {
        return None;
    }
    Some((name.clone(), applied))
}

/// Whether `stmt` is an `our` declaration.
// Cost: O(1).
pub(crate) fn declares_our(stmt: &Stmt) -> bool {
    matches!(stmt, Stmt::VarDecl { is_our: true, .. })
}

/// The prologue statements that apply `applied` to the variable `name`, with
/// `Variable.block.add_phaser` filing under `site`.
pub(crate) fn trait_body(
    name: &str,
    applied: &[(String, Option<Expr>)],
    site: &str,
    owner: &str,
    is_our: bool,
) -> Vec<Stmt> {
    let step = |op| Stmt::VarTrait {
        name: name.to_string(),
        op,
    };
    let mut body = vec![
        Stmt::Expr(read_var(name)),
        step(VarTraitOp::Site(Some(VarTraitSite {
            site: site.to_string(),
            owner: owner.to_string(),
        }))),
    ];
    for (trait_name, arg) in applied {
        body.push(step(VarTraitOp::Apply {
            trait_name: trait_name.clone(),
            arg: arg.clone(),
            is_our,
        }));
    }
    body.push(step(VarTraitOp::Site(None)));
    body
}

/// Whether `body` is a `BEGIN` body [`trait_body`] built: the lifted trait
/// application of a declaration, whose trait arguments the source wrote in
/// the declaration's own scope (`my @c is probe(my $r)` declares `$r` there).
// Cost: O(1).
pub(crate) fn is_trait_body(body: &[Stmt]) -> bool {
    matches!(
        body.get(1),
        Some(Stmt::VarTrait {
            op: VarTraitOp::Site(Some(_)),
            ..
        })
    )
}

/// The declaration `decl` of the lifted variable `name`, keeping the value
/// the block's ENTER queue may already have seeded through `Variable.var`, as
/// Rakudo's pre-allocated lexical does.
pub(crate) fn seeded_decl(name: &str, decl: Stmt) -> Stmt {
    let step = |op| Stmt::VarTrait {
        name: name.to_string(),
        op,
    };
    Stmt::SyntheticBlock(vec![
        step(VarTraitOp::SeedStash),
        decl,
        step(VarTraitOp::SeedRestore),
    ])
}

/// The step that replays the `replay`-kind phasers filed under `site` for
/// the variable `name`.
pub(crate) fn replay_call(name: &str, site: &str, replay: &str) -> Stmt {
    Stmt::VarTrait {
        name: name.to_string(),
        op: VarTraitOp::Replay {
            site: site.to_string(),
            kind: replay.to_string(),
        },
    }
}

/// The `ENTER`/`LEAVE`/`KEEP`/`UNDO` phasers a scope with a lifted declaration
/// of `name` gets: each replays the phasers of its kind filed under `site`.
pub(crate) fn entry_phasers(name: &str, site: &str) -> Vec<Stmt> {
    REPLAYED_KINDS
        .iter()
        .map(|(kind, replay)| {
            let mut body = vec![replay_call(name, site, replay)];
            // Rakudo runs a `PRE`/`POST` a trait added without checking its
            // verdict; the phaser's own condition always holds.
            let condition = matches!(kind, PhaserKind::Pre | PhaserKind::Post).then(|| {
                body.push(Stmt::Expr(Expr::Literal(crate::ast::Literal::TRUE)));
                crate::symbol::Symbol::intern("{ ... }")
            });
            Stmt::Phaser {
                spans: Default::default(),
                kind: kind.clone(),
                body,
                condition,
                end_index: None,
                bare: false,
                scope: 0,
            }
        })
        .collect()
}

/// `stmt`, a declaration [`liftable_traits`] answered, without the user
/// traits it applies: its static half.
// Cost: O(t), t = traits of the declaration.
pub(crate) fn strip_user_traits(stmt: &mut Stmt) {
    if let Stmt::VarDecl {
        custom_traits,
        marks,
        ..
    } = stmt
    {
        let before = custom_traits.len();
        custom_traits.retain(|(t, _)| t.starts_with("__"));
        if custom_traits.len() != before {
            marks.user_traits_lifted = true;
        }
    }
}

/// The name of the variable `name` reads as an expression.
// Cost: O(1).
fn read_var(name: &str) -> Expr {
    match name.as_bytes().first() {
        Some(b'@') => Expr::ArrayVar(name[1..].to_string()),
        Some(b'%') => Expr::HashVar(name[1..].to_string()),
        Some(b'&') => Expr::CodeVar(name[1..].to_string()),
        _ => Expr::Var(name.to_string()),
    }
}

static SITE_COUNTER: AtomicU64 = AtomicU64::new(0);

/// A fresh site key for a declaration whose traits the parser runs: what
/// `Variable.block.add_phaser` files its phasers under.
// Cost: O(1).
pub(crate) fn next_parse_site() -> String {
    let n = crate::anon_names::next_id(crate::anon_names::AnonKind::BeginSlot, &SITE_COUNTER);
    format!("__var_trait_parse_site_{n}")
}
