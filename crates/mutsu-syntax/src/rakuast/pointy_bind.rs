//! The head statements that bind a pointy block's parameter to the value a
//! control statement tested or topicalized: `given EXPR -> PARAM`, `with` /
//! `if COND -> PARAM`. One implementation for the parser's expansion and for
//! `rakuast::lower` (a hand-built `Statement::Given` over a `PointyBlock`).

use crate::ast::var_marks::TermMark;
use crate::ast::{AssignOp, Expr, ParamDef, ReadonlyKind, Stmt};
use crate::symbol::Symbol;

/// Build the head statement that binds a pointy-block parameter to the topic.
///
/// A plain (aliasing) parameter uses `:=` so the compiler/VM writes the
/// parameter's final value back to the topic source — `given @a -> @p { @p.push }`
/// aliases `@a`, matching Raku. `is copy` uses `=` (a fresh copy) so nothing is
/// written back. The declaration reads its value through `Expr::GivenPointyTopic`,
/// independently of dynamic `$_`.
pub fn pointy_topic_bind(pd: &ParamDef) -> Stmt {
    let binding = pointy_topic_bind_inner(pd);
    // Such a block has no `$_` of its own: `$_` in it is the enclosing topic.
    // The mark tells the compiler, whose `given` op then leaves `$_` alone.
    if pd.name != "_" {
        return crate::ast::var_marks::with_restore_pointy_given_topic(binding);
    }
    binding
}

fn pointy_topic_bind_inner(pd: &ParamDef) -> Stmt {
    let unpacked = if super::for_capture::is_capture(pd) {
        // `given $x -> |c`: the capture holds the topic, `\($x)`.
        let topic = Expr::GivenPointyTopic;
        Some(super::for_capture::capture_binds(pd, topic))
    } else if let Some(sub_params) = &pd.sub_signature {
        let topic = Expr::GivenPointyTopic;
        // A destructuring parameter (`given $obj -> (:@list, |) { ... }`,
        // ASTQuery::Match) binds nothing under its own name: it unpacks the
        // topic into the sub-signature's lexicals. That unpack is the same
        // operation `for` performs, so it is the shared lowering that does it
        // here — the topic is declared under the parameter's synthetic name
        // first, exactly as `for` declares `__for_unpack`, and the binds read
        // from that name. Dropping the sub-signature (which is what this
        // function did before) left `@list` unbound and silently empty.
        let target = if pd.name.is_empty() {
            crate::ast::PARENS_PARAM
        } else {
            pd.name.as_str()
        };
        let mut stmts = vec![Stmt::VarDecl {
            marks: Default::default(),
            anonymous: false,
            name: target.to_string(),
            expr: topic,
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: true,
            constant: None,
            bind: None,
            where_constraint: None,
        }];
        // An aggregate-sigil pattern (`-> % (:$k is rw)`) BINDS the topic, so its
        // elements alias the source rather than a copy.
        if target.starts_with(['@', '%']) {
            stmts = vec![crate::ast::var_marks::bound_decl_group(stmts.remove(0))];
        }
        crate::param_destructure::destructure_declaring(target, sub_params, &mut stmts);
        Some(stmts)
    } else {
        None
    };
    if let Some(stmts) = unpacked {
        return Stmt::SyntheticBlock(stmts);
    }
    let topic = Expr::GivenPointyTopic;
    if is_plain_topic(pd) {
        // The block's own `$_`, bound to the value of the topic: a read-only
        // parameter, with no lexical beside the `$_` that the block restores.
        return Stmt::Assign {
            name: pd.name.clone(),
            expr: Expr::Itemize(Box::new(topic)),
            op: crate::ast::AssignOp::Bind,
            target_is_sigilless: false,
        };
    }
    if pd.name == "_" && !pd.sigilless {
        // `-> $_ is copy`, `<-> $_`: the container that the parameter would be
        // is made under a hidden name, and the block's `$_` bound to it. A
        // lexical called `_` would answer for the enclosing `$_` after the block.
        let mut hidden = pd.clone();
        hidden.name = GIVEN_POINTY_TOPIC.to_string();
        let own_topic = Stmt::Assign {
            name: pd.name.clone(),
            expr: Expr::Var(GIVEN_POINTY_TOPIC.to_string()),
            op: AssignOp::Bind,
            target_is_sigilless: false,
        };
        return Stmt::SyntheticBlock(vec![pointy_topic_bind_inner(&hidden), own_topic]);
    }
    if pd.traits.iter().any(|t| t == "copy") {
        // `is copy` is a fresh, writable copy with no link to the source. Use a
        // plain assignment (not `:=`, so the compiler does not treat it as a
        // writeback alias). For `@`/`%` params flatten the topic first
        // (`@p = $_.list` / `%p = $_.hash`) so a copy of an array/hash topic
        // does not nest inside a single element (`$_` is an itemized container).
        let expr = if pd.name.starts_with('@') {
            method_call(topic, "list")
        } else if pd.name.starts_with('%') {
            method_call(topic, "hash")
        } else if pd.sigilless {
            topic
        } else {
            // One item, which a `$_` bound to the parameter shows too.
            Expr::Itemize(Box::new(topic))
        };
        Stmt::VarDecl {
            marks: crate::ast::var_marks::VarMarks {
                pointy_copy: true,
                pointy_param: true,
                ..Default::default()
            },
            anonymous: false,
            name: pd.name.clone(),
            expr,
            type_constraint: pd.pointy_type_constraint().map(str::to_string),
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: true,
            constant: None,
            bind: None,
            where_constraint: None,
        }
    } else if pd
        .type_constraint
        .as_deref()
        .is_some_and(|ty| ty.starts_with(|c: char| c.is_ascii_lowercase()))
    {
        // Native-typed lexicals cannot participate in `:=` binding. A native
        // pointy parameter receives a checked/unboxed value in its own lexical
        // container, matching ordinary native routine parameters. It still
        // needs `VarMarks::pointy_native_param` so the compiler recognizes it as the
        // given/with pointy parameter (see the matching detection in
        // `compiler/stmt.rs`'s `pointy_param_name`) — without it, `is rw`
        // writeback never fires because `Given`'s `pointy_param_idx` stays
        // `None`, the same way the general branch below needs a bound declaration.
        let decl = Stmt::VarDecl {
            marks: crate::ast::var_marks::VarMarks {
                pointy_native_param: true,
                ..Default::default()
            },
            anonymous: false,
            name: pd.name.clone(),
            expr: topic,
            type_constraint: pd.type_constraint.clone(),
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: true,
            constant: None,
            bind: None,
            where_constraint: None,
        };
        if pd.traits.iter().any(|t| t == "rw") {
            decl
        } else {
            Stmt::SyntheticBlock(vec![
                decl,
                Stmt::MarkReadonly(pd.name.clone(), ReadonlyKind::Alias),
            ])
        }
    } else if pd.name.starts_with('&') {
        // A `&`-sigil parameter (`given $code -> &to-run { … }`) declares a
        // fresh lexical code alias. It must NOT go out as a bare `&f := $_`:
        // that is `Code items cannot be rebound` in Raku, and mutsu's compiler
        // rejects it as such (`OpCode::AssignReadOnly`). A code alias has no
        // writeback semantics to lose, so a declaration is the exact form.
        Stmt::VarDecl {
            marks: crate::ast::var_marks::VarMarks {
                pointy_param: true,
                ..Default::default()
            },
            anonymous: false,
            name: pd.name.clone(),
            expr: Expr::GivenPointyTopic,
            type_constraint: pd.pointy_type_constraint().map(str::to_string),
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: false,
            constant: None,
            bind: None,
            where_constraint: None,
        }
    } else {
        // A pointy parameter is a declaration, not an assignment to an
        // enclosing same-named lexical. Use the same bound declaration as
        // `my $x := EXPR`; this both preserves aliasing and lets block-scope
        // tracking restore the outer binding when the given body exits.
        //
        // A `@`/`%` pointy param is always a fully-writable alias regardless of
        // any trait (verified against raku: `given @a -> @p { @p[0] = 99 }`
        // mutates `@a` with no `is rw` needed). Only a plain scalar (`$`,
        // stored here WITHOUT a sigil prefix — see `parse_pointy_param`'s
        // `param_name` construction) pointy param defaults to readonly,
        // lifted with `is rw`. Sigilless (`\a`) bindings are excluded too.
        // `is raw` takes what the topic is: a container to write, or a value,
        // which the bind itself leaves read-only.
        let raw = pd.traits.iter().any(|t| t == "raw");
        let readonly = !pd.name.starts_with(['@', '%'])
            && !pd.sigilless
            && !raw
            && !pd.traits.iter().any(|t| t == "rw");
        // A plain `$x` or `$_` holds an Array or a List as one item (#24172).
        let topic = if holds_one_item(pd) {
            Expr::Itemize(Box::new(topic))
        } else {
            topic
        };
        let mut stmts = vec![Stmt::VarDecl {
            marks: crate::ast::var_marks::VarMarks {
                bound: true,
                pointy_param: pd.name.starts_with(['@', '%']) && pd.type_constraint.is_none(),
                pointy_readonly: is_fixed_param(pd),
                pointy_raw: raw,
                // A sigilless parameter (`given $x -> \ex`) is a term: the body spells
                // it as a bare word, so, as for `with`/`if` (`simple_pointy_bind`), the
                // declaration says the name reads from its slot and is not a
                // `$`-scalar (#11898).
                term: if pd.sigilless {
                    TermMark::Bound
                } else {
                    TermMark::No
                },
                ..Default::default()
            },
            anonymous: false,
            name: pd.name.clone(),
            expr: topic,
            type_constraint: pd.type_constraint.clone(),
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: true,
            constant: None,
            // The declaration of `my $x := EXPR`, read-only over a bare value.
            bind: raw.then_some(crate::ast::bind_decl::BindKind::Scalar),
            where_constraint: pd.where_constraint.clone(),
        }];
        if readonly {
            stmts.push(Stmt::MarkReadonly(pd.name.clone(), ReadonlyKind::Alias));
        }
        crate::ast::var_marks::bind_group(stmts)
    }
}

/// Bind a control statement's pointy parameter to the (once-evaluated)
/// condition value.
///
/// A **sigilless** parameter (`with $x -> \\v { ... }`) is a term binding, not an
/// ordinary lexical: the body spells it as a bare word, so the declaration has
/// to carry [`TermMark::Readonly`], which tells the compiler this name reads
/// from its local slot. Without it `with 1 -> \\v { say v }` declared
/// `v` and then read the bare word as a package lookup, printing `(Any)` where
/// rakudo prints `1` (#7954). The marker also makes the binding read-only,
/// which is what rakudo gives a `\\name` parameter.
pub fn simple_pointy_bind(name: &str, source: &Expr, sigilless: bool) -> Stmt {
    Stmt::VarDecl {
        marks: crate::ast::var_marks::VarMarks {
            term: sigilless_term(sigilless),
            pointy_param: true,
            pointy_readonly: !sigilless,
            ..Default::default()
        },
        anonymous: false,
        name: name.to_string(),
        expr: positional_param_source(name, source),
        type_constraint: name.starts_with('&').then(|| "Callable".to_string()),
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        has_initializer: false,
        constant: None,
        bind: None,
        where_constraint: None,
    }
}

/// The initializer of a pointy `@` parameter declared from a control
/// statement's condition value (`with EXPR -> @l`, `if EXPR -> @l`). The
/// parameter binds the way a signature's `@` parameter does: an itemized
/// aggregate binds as itself and a Seq through `PositionalBindFailover`
/// (`DeitemizeForBind`'s `.list`). A plain `my @l = $tmp` would keep a
/// `$`-held Seq as ONE element, as `@`-assignment must
/// (`with $seq -> @l { @l.elems }` is the Seq's length, not 1).
fn positional_param_source(name: &str, source: &Expr) -> Expr {
    if name.starts_with('@') {
        Expr::DeitemizeForBind(Box::new(source.clone()))
    } else {
        source.clone()
    }
}

/// The term mark of a pointy parameter: a sigilless one is a readonly term.
fn sigilless_term(sigilless: bool) -> TermMark {
    if sigilless {
        TermMark::Readonly
    } else {
        TermMark::No
    }
}

/// Whether the parameter `pd` puts its argument in a read-only container of
/// its own: a `$x` or `$_` with no trait.
// Cost: O(t), t = traits of the parameter.
pub(super) fn holds_one_item(pd: &ParamDef) -> bool {
    is_fixed_param(pd)
        && !pd.name.starts_with(['@', '%', '&'])
        && !pd.traits.iter().any(|t| t == "raw")
}

/// Whether `pd` is a bare `$_`, with no type, trait or `where` of its own.
// Cost: O(1).
pub(super) fn is_plain_topic(pd: &ParamDef) -> bool {
    pd.name == "_"
        && !pd.sigilless
        && pd.traits.is_empty()
        && pd.type_constraint.is_none()
        && pd.where_constraint.is_none()
        && pd.sub_signature.is_none()
}

/// Whether the parameter `pd` cannot be bound again: only `is rw` and
/// `is copy` leave a name for `:=` to change.
// Cost: O(t), t = traits of the parameter.
pub(super) fn is_fixed_param(pd: &ParamDef) -> bool {
    !pd.sigilless && !pd.traits.iter().any(|t| t == "rw" || t == "copy")
}

/// Build the declaration used for a pointy parameter on a non-lvalue topic.
///
/// This is the copy-style counterpart of [`pointy_topic_bind`].  The older
/// helper accepted only the parameter name and sigilless flag, which dropped a
/// coercion/type constraint when `with`/`if` lowered `-> Int() $value` to a
/// synthetic `VarDecl`.  Keep the full parameter metadata here so the normal
/// declaration binder performs the same conversion and checks as an ordinary
/// lexical initialization.
pub fn pointy_param_bind_decl(pd: &ParamDef, source: &Expr) -> Stmt {
    Stmt::VarDecl {
        marks: crate::ast::var_marks::VarMarks {
            term: sigilless_term(pd.sigilless),
            pointy_param: true,
            pointy_readonly: !pd.sigilless
                && !pd
                    .traits
                    .iter()
                    .any(|t| matches!(t.as_str(), "rw" | "raw" | "copy")),
            ..Default::default()
        },
        anonymous: false,
        name: pd.name.clone(),
        expr: positional_param_source(&pd.name, source),
        type_constraint: pd.pointy_type_constraint().map(str::to_string),
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        has_initializer: true,
        constant: None,
        bind: None,
        where_constraint: pd.where_constraint.clone(),
    }
}

/// Build a zero-argument method call expression (`$expr.NAME`).
fn method_call(target: Expr, name: &str) -> Expr {
    Expr::MethodCall {
        target: Box::new(target),
        name: Symbol::intern(name),
        args: Vec::new(),
        modifier: None,
        quoted: false,
        sugar: false,
    }
}

/// Build a `$_ = <expr>` assignment statement for topicalization.
pub fn topicalize(expr: &Expr) -> Stmt {
    Stmt::Assign {
        name: "_".to_string(),
        op: AssignOp::Assign,
        expr: expr.clone(),
        target_is_sigilless: false,
    }
}

/// The hidden lexical whose container the `$_` of `given EXPR -> $_ is copy`
/// (or `<-> $_`) is bound to.
pub const GIVEN_POINTY_TOPIC: &str = "__mutsu_given_pointy_topic";

/// The hidden lexical that holds the topic of `given EXPR -> Type $x` while
/// the block is called with it (see [`given_pointy_body`]).
pub const GIVEN_POINTY_ARG: &str = "__mutsu_given_pointy_arg";

/// The body of `given EXPR -> PARAM { BODY }` after the parser's expansion: the
/// parameter bind (or the autothreading call) around the written body.
/// `rakuast::lower` calls it too, so a hand-built `Statement::Given`
/// over a `PointyBlock` expands the same way.
///
/// `may_be_junction` tells that the topic can be a Junction, which a `@` or
/// `%` parameter does not take either.
// Cost: O(n), n = size of the body.
pub fn given_pointy_body(
    pd: crate::ast::ParamDef,
    body: Vec<Stmt>,
    may_be_junction: bool,
) -> Vec<Stmt> {
    let mut body = body;
    if pointy_param_autothreads(&pd) || (may_be_junction && is_plain_aggregate(&pd)) {
        // `given %r.all.value -> Any $_ { ... }`: the block is CALLED with
        // the topic, so a Junction autothreads over a parameter whose type
        // rejects it (Benchmark's statistics test) instead of failing the
        // bind. Same lowering as `if COND -> sig { ... }`.
        //
        // The call happens after the enclosing `$_` is restored (#22100): the
        // block's own `$_` is the outer topic, as for every other pointy
        // parameter. The topic is read into a hidden lexical first, by the
        // declaration that carries the restore mark.
        return call_with_topic(vec![pd], body);
    } else {
        let binding = pointy_topic_bind(&pd);
        body.insert(0, binding);
    }
    body
}

/// The body of a `given` that calls `body`, a pointy block with `defs`, with
/// the topic: its own signature binds it, and its `$_` is the enclosing one.
// Cost: O(1) (the parts are moved).
pub(super) fn call_with_topic(defs: Vec<ParamDef>, body: Vec<Stmt>) -> Vec<Stmt> {
    let mut call =
        super::loop_bind::call_pointy(defs, body, vec![Expr::Var(GIVEN_POINTY_ARG.to_string())]);
    call.insert(0, hidden_topic_arg());
    call
}

/// The head statement of a `given` block that takes its topic as an argument
/// and not as `$_`: it reads the topic into a hidden lexical, and `$_` is the
/// enclosing one again after it.
// Cost: O(1).
pub fn hidden_topic_arg() -> Stmt {
    crate::ast::var_marks::with_restore_pointy_given_topic(Stmt::VarDecl {
        marks: Default::default(),
        anonymous: false,
        name: GIVEN_POINTY_ARG.to_string(),
        expr: Expr::GivenPointyTopic,
        type_constraint: None,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        has_initializer: true,
        constant: None,
        bind: None,
        where_constraint: None,
    })
}

/// Whether `pd` is a `@a` or `%h` that aliases its argument.
// Cost: O(1).
fn is_plain_aggregate(pd: &ParamDef) -> bool {
    pd.name.starts_with(['@', '%']) && pd.traits.is_empty() && pd.sub_signature.is_none()
}

/// Whether a `given ... -> PARAM` binds by calling the block: a plain scalar
/// parameter whose declared type does not itself accept a Junction, so the call
/// autothreads, or a slurpy one. Every other shape (untyped, `Mu`/`Junction`,
/// sub-signatures,
/// `is rw`/`is raw`, `@`/`%`/`&` sigils) keeps the inline bind.
fn pointy_param_autothreads(pd: &crate::ast::ParamDef) -> bool {
    // Only the signature binder collects the topic into a slurpy, and refuses
    // it for a named parameter.
    if pd.named || pd.slurpy || pd.double_slurpy || pd.onearg {
        return true;
    }
    // So does only the binder check a `where` clause. `is rw` and `is raw` need
    // the topic's container, which a call through a hidden lexical loses.
    if pd.where_constraint.is_some()
        && !pd.sigilless
        && !pd.traits.iter().any(|t| t == "rw" || t == "raw")
    {
        return true;
    }
    let Some(ty) = pd.type_constraint.as_deref() else {
        return false;
    };
    let base = ty
        .trim_end_matches(":D")
        .trim_end_matches(":U")
        .trim_end_matches(":_");
    !matches!(base, "Mu" | "Junction")
        && pd.sub_signature.is_none()
        && pd.traits.iter().all(|t| t == "copy")
        && !pd.name.starts_with(['@', '%', '&'])
        && !pd.sigilless
        && !pd.named
        && !pd.is_variadic()
}
