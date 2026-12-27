//! `RakuAST::Node.visit-children` (ADR-11276 §9, slice 3D).
//!
//! A RakuAST node is the opaque shape `RakuAstNode`, and `RakuAST::Origin` and
//! `RakuAST::Origin::Source` instances are opaque shapes of their own
//! (`value/dispatch_shape/opaque.rs`); the rows are `OWNER_ONLY` under the
//! owners those shapes name.
//!
//! The same file holds the rows of `RakuAST::Origin` (a node's `.origin`) and
//! `RakuAST::Origin::Source` (its `.source`). A statement node records only
//! the range it occupies: `from` and `to` are character offsets into the
//! unit's source, which `.source` answers, and `Source.original-line` finds the
//! line of an offset by binary search (ADR-10723 §4; `rakuast::unit_source`).

use super::super::{Handler, MethodRow, Named, RowFlags};
pub(super) use super::rakuast_external_value::external_value;
use super::rakuast_fileline::{fileline, original_file};
use super::rakuast_origin_text::origin_str;
use crate::rakuast::Item;
use crate::rakuast::{RakuAstFieldValue, RakuAstNode};
use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::ItemValueExt;
use crate::value::{RuntimeError, Value, ValueView};

macro_rules! origin_row {
    ($owner:literal, $name:literal, $arity:literal, $handler:ident) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: $arity,
            handler: Handler::Narrow($handler),
            flags: RowFlags::OWNER_ONLY,
            named: &[],
        }
    };
}

/// A one-argument row of the node class `$owner` that takes any argument (a
/// node).
macro_rules! node_row {
    ($owner:literal, $name:literal, $handler:expr) => {
        MethodRow {
            owner: $owner,
            name: $name,
            arity: 1,
            handler: Handler::Narrow($handler),
            flags: RowFlags::OWNER_ONLY.or(RowFlags::ANY_ARGS),
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    // `.DEPARSE(*@roles)`: rakudo's own `RakuAST::Deparse`, run as Raku code
    // (ADR-14845); `run_prelude_deparse.rs` declares the routine called here.
    MethodRow {
        owner: "RakuAST::Node",
        name: "DEPARSE",
        arity: 0,
        handler: Handler::Interp(deparse),
        flags: RowFlags::OWNER_ONLY
            .or(RowFlags::ANY_ARGS)
            .or(RowFlags::SLURPY),
        named: &[],
    },
    // `.fileline`: an undocumented rakudo method that `static::CLI`'s analysis
    // reads (maintainer-approved, #15531): `"<file>:<line>"` of the node's
    // origin, `Nil` for a node without one.
    origin_row!("RakuAST::Node", "fileline", 0, fileline),
    origin_row!("RakuAST::Sinkable", "sunk", 0, sunk),
    origin_row!(
        "RakuAST::Statement::For",
        "is-block-statement",
        0,
        block_statement
    ),
    origin_row!(
        "RakuAST::Statement::Loop",
        "is-block-statement",
        0,
        block_statement
    ),
    MethodRow {
        owner: "RakuAST::Node",
        name: "visit-children",
        arity: 1,
        handler: Handler::Interp(visit_children),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    // The builders that change a node in place (`$list.add-statement($s)`):
    // each answers only the node class Rakudo declares it on
    // (`Value::rakuast_add_child`, `Value::rakuast_set_field`).
    node_row!("RakuAST::StatementList", "add-statement", |t, a| t
        .rakuast_add_child("add-statement", a[0].clone())),
    node_row!("RakuAST::StatementList", "unshift-statement", |t, a| t
        .rakuast_add_child("unshift-statement", a[0].clone())),
    node_row!("RakuAST::StatementList", "add-doc-block", |t, a| t
        .rakuast_add_child("add-doc-block", a[0].clone())),
    // `insert-doc-block($i, $block)`: rakudo splices the block in among the
    // statements as `insert-statement` does, without counting code ones.
    MethodRow {
        owner: "RakuAST::StatementList",
        name: "insert-doc-block",
        arity: 2,
        handler: Handler::Narrow(|t, a| t.rakuast_insert_statement(&a[0], &a[1])),
        flags: RowFlags::OWNER_ONLY.or(RowFlags::ANY_ARGS),
        named: &[],
    },
    MethodRow {
        owner: "RakuAST::StatementList",
        name: "insert-statement",
        arity: 2,
        handler: Handler::Narrow(|t, a| t.rakuast_insert_statement(&a[0], &a[1])),
        flags: RowFlags::OWNER_ONLY.or(RowFlags::ANY_ARGS),
        named: &[],
    },
    node_row!("RakuAST::ArgList", "push", |t, a| t
        .rakuast_add_child("push", a[0].clone())),
    node_row!("RakuAST::ArgList", "replace-args", |t, a| t
        .rakuast_replace_args(&a[0])),
    MethodRow {
        owner: "RakuAST::ArgList",
        name: "set-arg-at-pos",
        arity: 2,
        handler: Handler::Narrow(|t, a| t.rakuast_set_arg_at_pos(&a[0], &a[1])),
        flags: RowFlags::OWNER_ONLY.or(RowFlags::ANY_ARGS),
        named: &[],
    },
    node_row!("RakuAST::ArgList", "unshift", |t, a| t
        .rakuast_add_child("unshift", a[0].clone())),
    node_row!("RakuAST::CompUnit", "replace-statement-list", |t, a| t
        .rakuast_set_field("replace-statement-list", a[0].clone())),
    // `$*CU.add-check-code({ ... })`: an undocumented rakudo method that
    // `static::CLI` calls (maintainer-approved, #15513); queues the closure
    // for the unit's CHECK phase.
    node_row!("RakuAST::CompUnit", "add-check-code", |t, a| {
        crate::unit_values::add_check_code(t.clone(), a[0].clone());
        Some(Ok(Value::NIL))
    }),
    node_row!(
        "RakuAST::Statement::Expression",
        "set-expression",
        |t, a| t.rakuast_set_field("set-expression", a[0].clone())
    ),
    // One row serves both classes (a name is declared once); the handler
    // refuses any other node.
    node_row!("RakuAST::ApplyInfix", "add-colonpair", |t, a| t
        .rakuast_add_colonpair(a[0].clone())),
    // `Declaration::External::*.compile-time-value`: what a core name
    // resolves to, read from the interpreter on demand (#15610).
    MethodRow {
        owner: "RakuAST::Declaration::External::Setting",
        name: "compile-time-value",
        arity: 0,
        handler: Handler::Interp(external_value),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    MethodRow {
        owner: "RakuAST::Declaration::External::Constant",
        name: "compile-time-value",
        arity: 0,
        handler: Handler::Interp(external_value),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    // `RakuAST::Parameter.meta-object`: the `Parameter` the node declares
    // (`static::Analyzer` reads its type, `rw`, `copy`, ...; #15610).
    MethodRow {
        owner: "RakuAST::Parameter",
        name: "meta-object",
        arity: 0,
        handler: Handler::Interp(parameter_meta_object),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    MethodRow {
        owner: "RakuAST::Declaration::LexicalPackage",
        name: "compile-time-value",
        arity: 0,
        handler: Handler::Interp(external_value),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    // `Origin.as-match`: an undocumented rakudo method that `static::CLI`'s
    // analysis calls (maintainer-approved, #15597): the span as a match-like
    // object carrying the file, line and offsets.
    origin_row!("RakuAST::Origin", "as-match", 0, origin_as_match),
    origin_row!("RakuAST::Origin::Match", "file", 0, match_file),
    origin_row!("RakuAST::Origin::Match", "line", 0, match_line),
    origin_row!("RakuAST::Origin::Match", "from", 0, origin_position),
    origin_row!("RakuAST::Origin::Match", "to", 0, origin_end),
    origin_row!("RakuAST::Origin::Match", "orig", 0, match_orig),
    super::narrow_row!("RakuAST::Origin::Match", "Str", 0, match_str),
    origin_row!("RakuAST::Origin::Match", "chars", 0, match_chars),
    origin_row!("RakuAST::Origin", "Str", 0, origin_str),
    origin_row!("RakuAST::Origin", "from", 0, origin_position),
    origin_row!("RakuAST::Origin", "to", 0, origin_end),
    origin_row!("RakuAST::Origin", "source", 0, origin_source),
    origin_row!("RakuAST::Origin::Source", "original-line", 1, original_line),
    origin_row!("RakuAST::Origin::Source", "original-file", 0, original_file),
    origin_row!("RakuAST::Origin::Source", "orig", 0, source_orig),
    origin_row!(
        "RakuAST::Origin::Source",
        "prepost-of-pos",
        1,
        prepost_of_pos
    ),
];

// Cost: O(d), d = wrapper depth.
fn sunk(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    let native = super::rakuast_visit::native_node(target)?;
    let ValueView::RakuAst(node) = native.view() else {
        return None;
    };
    crate::value::node_accessor_value(node, "sunk").map(Ok)
}

// Cost: O(d), d = wrapper depth.
fn block_statement(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if !args.is_empty() {
        return None;
    }
    let native = super::rakuast_visit::native_node(target)?;
    let ValueView::RakuAst(node) = native.view() else {
        return None;
    };
    crate::value::node_accessor_value(node, "is-block-statement").map(Ok)
}

/// `Origin.from` / `Origin.to`: the character range the node occupies.
// Cost: O(1).
fn origin_position(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let _ = args;
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    attributes
        .as_map()
        .get(crate::sym!("from"))
        .cloned()
        .map(Ok)
}

/// `compile-time-value` of a `RakuAST::Method` declared in a package of the
/// unit: the method object its class holds.
// Cost: O(1) plus the interpreter's method lookup.
fn method_value(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let ValueView::RakuAst(node) = target.view() else {
        return None;
    };
    let (owner, name) = crate::rakuast::declared_method(node)?;
    // A private method is in its class's private method table.
    if crate::value::node_accessor_value(node, "private").is_some_and(|v| v.truthy()) {
        if let Some(method) = interp.role_private_method_object(&owner, &name) {
            return Some(Ok(method));
        }
        let class = Value::package(Symbol::intern(&owner));
        let how = match interp.dispatch_how(&class, &[]) {
            Ok(how) => how,
            Err(err) => return Some(Err(err)),
        };
        let table = match interp.call_method_with_values(how, "private_method_table", vec![class]) {
            Ok(table) => table,
            Err(err) => return Some(Err(err)),
        };
        return Some(interp.call_method_with_values(table, "AT-KEY", vec![Value::str(name)]));
    }
    let found = interp.call_method_with_values(
        Value::package(Symbol::intern(&owner)),
        "^find_method",
        vec![Value::str(name)],
    );
    // A `multi` declaration's object is its own candidate.
    if let Ok(dispatcher) = &found
        && let Some(candidate) =
            super::rakuast_multi_candidate::multi_candidate(interp, dispatcher, node)
    {
        return Some(Ok(candidate));
    }
    Some(found)
}

/// `compile-time-value` of a unit-declared `RakuAST::Sub`: the routine of that name.
// Cost: O(1) plus the interpreter's lookup of the name.
pub(super) fn sub_value(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let ValueView::RakuAst(node) = target.view() else {
        return None;
    };
    // One row serves the declaration kinds (the first owner that declares a
    // name is the only one the walk asks).
    use crate::rakuast::RakuAstClass as K;
    match node.class {
        K::Method | K::Submethod => return method_value(interp, target, _args, _named),
        // An attribute default's `Method::Initializer` thunk is a method of
        // its own that no name reaches: its stand-in (#18814).
        K::MethodInitializer => return Some(routine_stand_in(interp, target, node)),
        // A scope's candidates joined to an outer family (#17826).
        K::VarDeclarationImplicitConstant => {
            return super::rakuast_compile_state::implicit_constant_value(
                interp, target, _args, _named,
            );
        }
        // A role body is the routine that builds the role (rakudo: a `Sub` over
        // `::$?CLASS` and the role's parameters); one object per body.
        K::RoleBody => {
            thread_local! {
                static BODIES: std::cell::RefCell<std::collections::HashMap<usize, Value>> =
                    std::cell::RefCell::new(std::collections::HashMap::new());
            }
            let key = node as *const crate::rakuast::RakuAstNode as usize;
            if let Some(known) = BODIES.with(|b| b.borrow().get(&key).cloned()) {
                return Some(Ok(known));
            }
            let made = interp.eval_code_string("sub (Mu $, |) { }");
            if let Ok(value) = &made {
                BODIES.with(|b| b.borrow_mut().insert(key, value.clone()));
            }
            return Some(made);
        }
        // A package declaration is its type object.
        K::Class | K::Role | K::Grammar | K::Module | K::Package => {
            let name = crate::rakuast::declared_package_qualified_name(node)?;
            return Some(Ok(Value::package(Symbol::intern(&name))));
        }
        // A subset's type: declared now when it is an anonymous one.
        K::TypeSubset => {
            if let Some((statement, name)) = crate::rakuast::anonymous_subset_declaration(node) {
                if let Err(err) = interp.eval_rakuast_node(&statement.to_value()) {
                    return Some(Err(err));
                }
                return Some(Ok(Value::package(Symbol::intern(&name))));
            }
            let name = node
                .origin
                .2
                .as_ref()
                .map(|n| n.to_string_value())
                .or_else(|| crate::rakuast::declared_package_name(node))?;
            // A named subset is declared when the unit runs; the analysis needs
            // its type (and `.^refinee`) at CHECK time, as rakudo has it.
            if !interp.types.registry().subsets.contains_key(&name) {
                let statement =
                    crate::rakuast::as_statement(&crate::rakuast::Item::from_value(target));
                if let Err(err) = interp.eval_rakuast_node(&statement.to_value()) {
                    return Some(Err(err));
                }
            }
            return Some(Ok(Value::package(Symbol::intern(&name))));
        }
        // A block's value is its closure.
        K::Block | K::PointyBlock => {
            let (statement, prologue) = {
                let env = interp.env();
                let in_env = |name: &str| {
                    env.contains_key(name)
                        || name
                            .strip_prefix('$')
                            .is_some_and(|bare| env.contains_key(bare))
                };
                // An outer lexical of the production's scope is bound per call
                // to that scope's latest frame (ADR-19959 §7.2).
                let outer = Interpreter::parse_position_outer_vars(node, &in_env);
                let statement = crate::rakuast::as_closure_statement(
                    &crate::rakuast::Item::from_value(target),
                    &|name: &str| in_env(name) || outer.iter().any(|(outer, ..)| outer == name),
                );
                (statement, Interpreter::outer_var_prologue(&outer))
            };
            return Some(
                interp.eval_rakuast_closure_with_prologue(&statement.to_value(), &prologue),
            );
        }
        // A quoted regex is the `Regex` it denotes (`/.../` evaluates to it).
        // The `my regex` its `<name>` assertions resolved to is declared
        // ahead of it, as the lexical rule the assertion calls.
        K::QuotedRegex | K::QuotedRegexRx => {
            let tree =
                crate::rakuast::regex_with_declarations(&crate::rakuast::Item::from_value(target));
            return Some(
                interp.eval_rakuast_node(
                    &(tree
                        .as_ref()
                        .unwrap_or(&crate::rakuast::Item::from_value(target)))
                    .to_value(),
                ),
            );
        }
        // `::T` is the generic type `T`: the same object a signature's
        // `--> T` returns, until a call binds it.
        K::TypeCapture => {
            let name = crate::rakuast::declared_package_name(node)?;
            crate::type_captures::note(&name);
            return Some(Ok(Value::package(Symbol::intern(&name))));
        }
        // `E::a` of the unit's `enum E`, a multi-part core type name.
        K::DeclarationResolvedConstant => {
            return super::rakuast_lookup_values::resolution_value(interp, target);
        }
        // A type name's value is the type its resolution names (#14916).
        K::TypeSimple
        | K::TypeSetting
        | K::TypeDefinedness
        | K::TypeParameterized
        | K::TypeCoercion => {
            return super::rakuast_lookup_values::lookup_value(interp, target);
        }
        // A constant's value is its initializer's, evaluated now.
        K::VarDeclarationConstant => {
            let init = crate::value::node_accessor_value(node, "initializer")?;
            let ValueView::RakuAst(init) = init.view() else {
                return None;
            };
            let expression = crate::value::node_accessor_value(init, "expression")?;
            return Some(interp.eval_rakuast_node(&expression));
        }
        _ => {}
    }
    let Some(name) = crate::rakuast::declared_sub_name(node) else {
        // An anonymous sub is its own closure; an outer lexical of the
        // production's scope is bound per call (ADR-19959 §7.2).
        if node.class != K::Sub {
            return None;
        }
        let prologue = {
            let env = interp.env();
            let outer = Interpreter::parse_position_outer_vars(node, &|name: &str| {
                env.contains_key(name)
                    || name
                        .strip_prefix('$')
                        .is_some_and(|bare| env.contains_key(bare))
            });
            Interpreter::outer_var_prologue(&outer)
        };
        return Some(interp.eval_rakuast_closure_with_prologue(target, &prologue));
    };
    let routine = interp.resolve_code_var(&name);
    // A CHECK phaser runs before the unit's subs are installed as lexicals,
    // but they are already in the function table (preregistered).
    if !matches!(routine.view(), ValueView::Sub(_))
        && !interp.has_proto(&name)
        && let Some(def) = interp.resolve_function(&name).map(|a| (*a).clone())
    {
        return Some(Ok(interp.sub_value_from_function_def(def)));
    }
    // A resolution's copy of a `multi` declaration carries no candidate
    // index; its `multiness` still says what it declares.
    let multi_index = crate::rakuast::declared_multi_candidate(node);
    let is_multi = multi_index.is_some() || super::rakuast_check_time_routine::declares_multi(node);
    // A nested scope's `proto` (written, or the one its first `multi`
    // implies) is not installed before its scope runs: the dispatcher over
    // the scope's candidates (#17826).
    if !matches!(routine.view(), ValueView::Sub(_))
        && let Some(dispatcher) =
            super::rakuast_check_time_routine::check_time_dispatcher(interp, node, &name)
    {
        return Some(dispatcher);
    }
    // A `sub` declared inside a nested block is installed when its block runs:
    // at CHECK time it is built from the node, with the declaration's identity.
    if !matches!(routine.view(), ValueView::Sub(_))
        && !interp.has_proto(&name)
        && !is_multi
        && let Some(result) =
            super::rakuast_check_time_routine::check_time_routine(interp, node, &name)
    {
        return Some(result);
    }
    // A `multi sub` is its own candidate of the dispatcher, as in rakudo.
    if is_multi
        && let Some(candidate) = super::rakuast_check_time_routine::declared_candidate(
            interp,
            node,
            &name,
            &routine,
            multi_index,
        )
    {
        return Some(candidate);
    }
    Some(Ok(routine))
}

/// `Parameter.meta-object` of a `RakuAST::Parameter` node.
// Cost: O(size of the parameter node).
pub(super) fn parameter_meta_object(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    // A slang action's `.meta-object` at parse time builds code of the unit
    // at the production's position (ADR-19959 §7.2).
    interp.at_parse_position(|interp| meta_object_of(interp, target, args, named))
}

// Cost: as `parameter_meta_object`.
fn meta_object_of(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let ValueView::RakuAst(node) = target.view() else {
        return None;
    };
    // A routine's meta-object is the routine itself; one row serves every class
    // (the dispatch shape holds one `meta-object` row), so the routine classes
    // are answered here too.
    if matches!(
        node.class,
        crate::rakuast::RakuAstClass::Sub
            | crate::rakuast::RakuAstClass::Method
            | crate::rakuast::RakuAstClass::Submethod
    ) {
        return routine_meta_object(interp, target, _args, _named);
    }
    // A package's meta-object is its type, declared ahead of `EVAL` when the
    // unit has not run yet (ADR-17472).
    if crate::rakuast_model::declared_ahead::is_package_class(node.class) {
        return Some(interp.package_node_meta_object(node));
    }
    // A block's meta-object is its closure, as its `compile-time-value`.
    if matches!(
        node.class,
        crate::rakuast::RakuAstClass::Block | crate::rakuast::RakuAstClass::PointyBlock
    ) {
        return sub_value(interp, target, _args, _named);
    }
    // A parameter of a routine the unit declares is that routine's own
    // `Parameter`, so the analysis can match it with the signature it dispatches
    // over (`$routine.signature.params[$i] === $node.meta-object`).
    if let Some(own) = routine_parameter(interp, node) {
        return Some(Ok(own));
    }
    Some(
        crate::rakuast::parameter_param_def(&crate::scope::NameScope::default(), node)
            .map(|def| {
                crate::value::signature::make_parameter_value_from_param_def(&def, Some(&*interp))
            })
            .map_err(Into::into),
    )
}

/// The `Parameter` the declared routine holds for the node's position.
// Cost: O(p) for the routine's signature, p = its parameters.
fn routine_parameter(
    interp: &mut Interpreter,
    node: &crate::rakuast::RakuAstNode,
) -> Option<Value> {
    let tag = crate::rakuast::declared_parameter_owner(node)?;
    let index: usize = tag.last()?.parse().ok()?;
    let routine = match tag.first()?.as_str() {
        "sub" => {
            let name = tag.get(1)?;
            let routine = interp.resolve_code_var(name);
            let routine = if matches!(routine.view(), ValueView::Sub(_)) {
                routine
            } else {
                let def = interp.resolve_function(name).map(|a| (*a).clone())?;
                interp.sub_value_from_function_def(def)
            };
            // A `multi` parameter belongs to its own candidate.
            match tag.get(2).and_then(|t| t.strip_prefix("multi:")) {
                Some(candidate) => {
                    let candidate: usize = candidate.parse().ok()?;
                    let candidates = interp
                        .call_method_with_values(routine, "candidates", Vec::new())
                        .ok()?;
                    let ValueView::Array(items, _) = candidates.view() else {
                        return None;
                    };
                    items.as_slice().get(candidate)?.clone()
                }
                None => routine,
            }
        }
        "method" => interp
            .call_method_with_values(
                Value::package(Symbol::intern(tag.get(1)?)),
                "^find_method",
                vec![Value::str(tag.get(2)?.clone())],
            )
            .ok()?,
        _ => return None,
    };
    let signature = interp
        .call_method_with_values(routine, "signature", Vec::new())
        .ok()?;
    let params = interp
        .call_method_with_values(signature, "params", Vec::new())
        .ok()?;
    let ValueView::Array(items, _) = params.view() else {
        return None;
    };
    let items = items.as_slice();
    // A method's signature starts with its invocant, which the node omits.
    let first_is_invocant = items.first().is_some_and(|first| {
        interp
            .call_method_with_values(first.clone(), "invocant", Vec::new())
            .is_ok_and(|v| v.truthy())
    });
    let offset = usize::from(tag.first().is_some_and(|k| k == "method") && first_is_invocant);
    items.get(index + offset).cloned()
}

/// `Origin.as-match`: a `RakuAST::Origin::Match` for the span: the unit's file,
/// the line the span begins on, its character offsets and the unit's text.
// Cost: O(1) plus a copy of the unit text handle.
fn origin_as_match(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    let origin = attributes.as_map();
    let mut match_attrs = std::collections::HashMap::new();
    for key in ["from", "to"] {
        match_attrs.insert(key.to_string(), origin.get(key).cloned()?);
    }
    match_attrs.insert(
        "line".to_string(),
        origin
            .get(crate::rakuast::unit_source::LINE_ATTR)
            .cloned()
            .unwrap_or_else(|| Value::int(1)),
    );
    let file = crate::unit_source_file::current()
        .map(|file| file.resolve().to_string())
        .unwrap_or_default();
    match_attrs.insert("file".to_string(), Value::str(file));
    if let Some(source) = origin.get("source")
        && let ValueView::Instance { attributes, .. } = source.view()
        && let Some(orig) = attributes
            .as_map()
            .get(crate::rakuast::unit_source::ORIG_ATTR)
    {
        match_attrs.insert("orig".to_string(), orig.clone());
    }
    Some(Ok(Value::make_instance(
        crate::sym!("RakuAST::Origin::Match"),
        match_attrs,
    )))
}

/// A `Match`-shaped origin's attribute, by name.
// Cost: O(1).
fn match_attr(target: &Value, name: &str) -> Option<Value> {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    attributes.as_map().get(name).cloned()
}

/// `Match.file`.
// Cost: O(1).
fn match_file(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    match_attr(target, "file").map(Ok)
}

/// `Match.line`: the 1-based line the span begins on.
// Cost: O(1).
fn match_line(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    match_attr(target, "line").map(Ok)
}

/// `Match.orig`: the whole unit text.
// Cost: O(1).
fn match_orig(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    match_attr(target, "orig").map(Ok)
}

/// `Match.Str`: the text of the span.
// Cost: O(n), n = chars of the unit up to the span's end.
fn match_str(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let (ValueView::Int(from), ValueView::Int(to)) = (
        match_attr(target, "from")?.view(),
        match_attr(target, "to")?.view(),
    ) else {
        return None;
    };
    let orig = match_attr(target, "orig")?.to_string_value();
    let text: String = orig
        .chars()
        .skip(from.max(0) as usize)
        .take((to - from).max(0) as usize)
        .collect();
    Some(Ok(Value::str(text)))
}

/// `Match.chars`: the length of the span.
// Cost: O(1).
fn match_chars(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let (ValueView::Int(from), ValueView::Int(to)) = (
        match_attr(target, "from")?.view(),
        match_attr(target, "to")?.view(),
    ) else {
        return None;
    };
    Some(Ok(Value::int((to - from).max(0))))
}

/// `Origin.to`.
// Cost: O(1).
fn origin_end(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    attributes.as_map().get(crate::sym!("to")).cloned().map(Ok)
}

/// `Origin.source`: the unit source an origin's positions index.
// Cost: O(1).
fn origin_source(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    if let ValueView::Instance { attributes, .. } = target.view()
        && let Some(source) = attributes.as_map().get(crate::sym!("source"))
    {
        return Some(Ok(source.clone()));
    }
    Some(Ok(Value::make_instance(
        crate::sym!("RakuAST::Origin::Source"),
        std::collections::HashMap::new(),
    )))
}

/// `Origin::Source.orig`: the text of the unit.
// Cost: O(1).
fn source_orig(target: &Value, _args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    attributes
        .as_map()
        .get(crate::rakuast::unit_source::ORIG_ATTR)
        .cloned()
        .map(Ok)
}

/// `Origin::Source.original-line($position)`: the 1-based line the character
/// offset `$position` is on, by binary search over the unit's line starts.
/// A source without an index (one built by hand) answers the position itself.
// Cost: O(log n), n = lines of the unit.
fn original_line(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Int(pos) = args.first()?.view() else {
        return None;
    };
    let ValueView::Instance { attributes, .. } = target.view() else {
        return None;
    };
    let map = attributes.as_map();
    let Some(starts) = map.get(crate::rakuast::unit_source::LINE_STARTS_ATTR) else {
        return Some(Ok(args[0].clone()));
    };
    let ValueView::Array(starts, _) = starts.view() else {
        return Some(Ok(args[0].clone()));
    };
    let line = starts
        .as_slice()
        .partition_point(|start| matches!(start.view(), ValueView::Int(s) if s <= pos));
    Some(Ok(Value::int(line.max(1) as i64)))
}

/// `Origin::Source.prepost-of-pos($position)`: the text before and after the
/// character offset `$position` (`crate::source_excerpt::prepost_of_pos`).
/// This is the excerpt a `===SORRY!===` shows around `<HERE>`.
// Cost: O(n), n = length of the unit's text.
fn prepost_of_pos(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let ValueView::Int(pos) = args.first()?.view() else {
        return None;
    };
    let orig = source_orig(target, &[])?.ok()?.to_string_value();
    let (pre, post) = crate::source_excerpt::prepost_of_pos(&orig, pos.max(0) as usize);
    Some(Ok(Value::array(vec![Value::str(pre), Value::str(post)])))
}

/// The child nodes of `node`, in field order: every field value that is itself
/// a RakuAST node, and every such element of a list field (a conditional's
/// `elsifs` clauses contribute their own children). Leaf payloads (a
/// name, a number) and the hidden `origin` are not nodes.
// Cost: O(f + c), f = fields of `node`, c = child nodes listed in them.
pub(crate) fn children(node: &RakuAstNode) -> Vec<Value> {
    Item::to_values(&child_items(node))
}

/// [`children`] as syntax-side items.
// Cost: O(f + c), see [`children`].
pub(crate) fn child_items(node: &RakuAstNode) -> Vec<Item> {
    let mut out = children_without_docs(node);
    out.splice(0..0, crate::rakuast::visit_order::of_trait_type(node));
    crate::rakuast::doc_children::insert(node, &mut out);
    crate::rakuast::method_initializer::insert_visit(node, &mut out);
    out
}

// Cost: O(f + c), f = fields of `node`, c = child nodes listed in them.
fn children_without_docs(node: &RakuAstNode) -> Vec<Item> {
    if let Some(ordered) = crate::rakuast::visit_order::where_declaration(node) {
        return ordered;
    }
    // The implicit parameters of a method's signature, and the expansion of a
    // public attribute variable, are visited though the source wrote neither.
    if let Some(with_signature) = crate::rakuast::implicit_signature::method_with_signature(node) {
        return field_children(&with_signature);
    }
    let role_body;
    let node = match crate::rakuast::implicit_signature::role_body_with_signature(node) {
        Some(with_signature) => {
            role_body = with_signature;
            &role_body
        }
        None => node,
    };
    if let Some(expansion) = crate::rakuast::implicit_signature::public_attribute_expansion(node) {
        return vec![expansion];
    }
    // A field Rakudo fills with an empty node is visited too.
    if let Some(filled) = crate::rakuast::empty_fields::materialized(node) {
        return children_without_docs(&filled);
    }
    // A package's traits are visited from its body.
    if let Some(package) = crate::rakuast_model::package_children::reshaped(node) {
        return field_children(&package);
    }
    if let Some(shaped) = rakudo_shaped_children(node) {
        return shaped;
    }
    field_children(node)
}

/// [`children`] for the nodes whose children are exactly their node-valued
/// fields.
// Cost: O(f + c), f = fields of `node`, c = child nodes listed in them.
fn field_children(node: &RakuAstNode) -> Vec<Item> {
    let mut out = Vec::new();
    // Rakudo's loops visit their condition before the body, whatever order the
    // constructor takes them in (`repeat { } while COND` has `body` first).
    let repeat = matches!(
        node.class,
        crate::rakuast::RakuAstClass::StatementLoopRepeatWhile
            | crate::rakuast::RakuAstClass::StatementLoopRepeatUntil
    );
    let visited = node.fields.iter().filter(|field| {
        !crate::rakuast::is_unvisited_field(node, field)
            && !crate::rakuast::is_unwalked_field(node, field)
    });
    let mut fields: Vec<_> = if repeat {
        let (condition, rest): (Vec<_>, Vec<_>) =
            visited.partition(|f| f.name == Some("condition"));
        condition.into_iter().chain(rest).collect()
    } else {
        visited.collect()
    };
    crate::rakuast::visit_order::reorder(node, &mut fields);
    for field in fields {
        match &field.value {
            RakuAstFieldValue::Node(v) if crate::rakuast::is_node_item(v) => {
                out.push(v.clone());
            }
            // Rakudo's conditionals visit each `elsif` / `orwith` clause's
            // condition and block directly, never the clause node itself.
            RakuAstFieldValue::List(items) if field.name == Some("elsifs") => {
                for item in items {
                    if let crate::rakuast::ItemView::RakuAst(clause) = item.view() {
                        out.extend(child_items(clause));
                    }
                }
            }
            RakuAstFieldValue::List(items) => out.extend(
                items
                    .iter()
                    .filter(|v| crate::rakuast::is_node_item(v))
                    .cloned(),
            ),
            _ => {}
        }
    }
    out
}

/// Rakudo's `visit-children` shape for the three nodes whose children are not
/// simply their field values (#14696):
///
/// - `ApplyInfix` visits its `Infix`, then an `ArgList` holding both operands
///   (mutsu stores `left`, `infix`, `right`);
/// - `ParameterTarget::Var` visits the `VarDeclaration::Simple` it declares,
///   which carries the parameter's explicit type (the `Parameter` hands that
///   down in a `declaration` field of the target it visits);
/// - `VarDeclaration::Simple` visits no `desigilname`.
// Cost: O(f), f = fields of `node`.
fn rakudo_shaped_children(node: &RakuAstNode) -> Option<Vec<Item>> {
    use crate::rakuast::{RakuAstClass, RakuAstField};
    let node_value = |name: &str| {
        node.fields.iter().find_map(|f| match &f.value {
            RakuAstFieldValue::Node(v)
                if f.name == Some(name) && crate::rakuast::is_node_item(v) =>
            {
                Some(v.clone())
            }
            _ => None,
        })
    };
    // The declaration a parameter's target visits is written where the
    // target is, so it has the target's range.
    let rakuast = |class, fields: Vec<RakuAstField>, origin: &crate::rakuast::NodeOrigin| {
        Item::rakuast(Box::new(RakuAstNode {
            class,
            fields,
            origin: origin.clone(),
        }))
    };
    match node.class {
        // `use lib "x"`: rakudo's `Pragma` visits none of its parts.
        RakuAstClass::Pragma => Some(Vec::new()),
        RakuAstClass::ApplyInfix => {
            let infix = node_value("infix")?;
            let (left, right) = (node_value("left")?, node_value("right")?);
            let args = [left, right]
                .into_iter()
                .map(|value| RakuAstField {
                    name: None,
                    value: RakuAstFieldValue::Node(value),
                })
                .collect();
            // Rakudo's `ArgList` of an infix application spans it.
            let arg_list = Item::rakuast(Box::new(RakuAstNode {
                class: RakuAstClass::ArgList,
                fields: args,
                origin: node.origin.clone(),
            }));
            let mut out = vec![infix, arg_list];
            out.extend(
                node.fields
                    .iter()
                    .filter(|f| f.name == Some("colonpairs"))
                    .filter_map(|f| match &f.value {
                        RakuAstFieldValue::List(items) => Some(items.iter().cloned()),
                        _ => None,
                    })
                    .flatten()
                    .filter(crate::rakuast::is_node_item),
            );
            Some(out)
        }
        // Rakudo's `Name` visits the expression of each `::(EXPR)` part
        // (`<::("w")>`, `::("w")`) and nothing else of its parts.
        RakuAstClass::Name => {
            let exprs: Vec<Item> = node
                .fields
                .iter()
                .filter_map(|f| match &f.value {
                    RakuAstFieldValue::List(items) => Some(items),
                    _ => None,
                })
                .flatten()
                .filter_map(|part| match part.view() {
                    crate::rakuast::ItemView::RakuAst(part)
                        if part.class == crate::rakuast::RakuAstClass::NamePartExpression =>
                    {
                        part.fields.iter().find_map(|f| match &f.value {
                            RakuAstFieldValue::Node(v) if crate::rakuast::is_node_item(v) => {
                                Some(v.clone())
                            }
                            _ => None,
                        })
                    }
                    _ => None,
                })
                .collect();
            // `infix:<|>`: the word quote of an operator's name is visited
            // too; `M::foo` visits nothing.
            let mut exprs = exprs;
            for f in node.fields.iter().filter(|f| f.name == Some("colonpairs")) {
                match &f.value {
                    RakuAstFieldValue::Node(v) if crate::rakuast::is_node_item(v) => {
                        exprs.push(v.clone())
                    }
                    RakuAstFieldValue::List(items) => exprs.extend(
                        items
                            .iter()
                            .filter(|v| crate::rakuast::is_node_item(v))
                            .cloned(),
                    ),
                    _ => {}
                }
            }
            Some(exprs)
        }
        // Rakudo's `Term::Enum` visits its `Name`, written where the term is.
        RakuAstClass::TermEnum => {
            let identifier = node.fields.iter().find_map(|f| match &f.value {
                RakuAstFieldValue::Node(v) => v.as_str().map(str::to_string),
                _ => None,
            })?;
            Some(vec![crate::rakuast::name_node_at(
                &identifier,
                &node.origin,
            )])
        }
        // `:$!x` / `:&!f`: an attributive target visits the attribute it
        // binds, not a declaration.
        RakuAstClass::ParameterTargetVar if let Some(name) = attributive_target(node) => {
            Some(vec![rakuast(
                RakuAstClass::VarAttribute,
                vec![RakuAstField {
                    name: None,
                    value: RakuAstFieldValue::Node(Item::str(name)),
                }],
                &node.origin,
            )])
        }
        // `proto sub f { * }`: the body visits an empty, unplaced
        // `StatementList`, as Rakudo's does.
        RakuAstClass::OnlyStar => Some(vec![rakuast(
            RakuAstClass::StatementList,
            Vec::new(),
            &Default::default(),
        )]),
        // `Rat()`: a coercion without a written constraint visits the implicit
        // `Type::Setting(Any)` its `.constraint` answers, as Rakudo's does.
        RakuAstClass::TypeCoercion if node_value("constraint").is_none() => Some(vec![
            node_value("base-type")?,
            crate::rakuast::node_accessor(node, "constraint")?,
        ]),
        RakuAstClass::ParameterTargetVar => Some(vec![
            node_value("declaration")
                .or_else(|| crate::rakuast::annotated_target_declaration(node))
                .or_else(|| {
                    (target_declaration(node) == RakuAstClass::VarDeclarationSimple)
                        .then(|| crate::rakuast::named_target_declaration(node))
                        .flatten()
                })
                .unwrap_or_else(|| rakuast(target_declaration(node), Vec::new(), &node.origin)),
        ]),
        // Rakudo visits a quoted regex's adverbs before its body.
        RakuAstClass::QuotedRegex | RakuAstClass::QuotedRegexRx
            if node.fields.iter().any(|f| f.name == Some("adverbs")) =>
        {
            let mut rest = node.clone();
            let (adverbs, mut fields): (Vec<_>, Vec<_>) = rest
                .fields
                .into_iter()
                .partition(|f| f.name == Some("adverbs"));
            let at = fields
                .iter()
                .position(|f| f.name == Some("body"))
                .unwrap_or(0);
            fields.splice(at..at, adverbs);
            rest.fields = fields;
            Some(field_children(&rest))
        }
        RakuAstClass::VarDeclarationSimple => {
            let mut rest = node.clone();
            rest.fields.retain(|f| f.name != Some("desigilname"));
            // Rakudo visits the traits after the initializer.
            let (traits, mut fields): (Vec<_>, Vec<_>) = rest
                .fields
                .into_iter()
                .partition(|f| f.name == Some("traits"));
            fields.extend(traits);
            rest.fields = fields;
            Some(field_children(&rest))
        }
        RakuAstClass::Parameter => {
            // An explicit type (a `Type::Simple`, `Int:D`'s
            // `Type::Definedness` or an application `Array[Int]`, not the
            // implicit `Any` setting type) belongs to the declaration of the
            // target too.
            let explicit_type = node_value("type").filter(|t| {
                matches!(t.view(), crate::rakuast::ItemView::RakuAst(n)
                if matches!(
                    n.class,
                    RakuAstClass::TypeSimple
                        | RakuAstClass::TypeParameterized
                        | RakuAstClass::TypeDefinedness
                        | RakuAstClass::TypeAnyDefinedness
                        | RakuAstClass::TypeCoercion
                ))
            })?;
            let target = node_value("target")?;
            let crate::rakuast::ItemView::RakuAst(target_node) = target.view() else {
                return None;
            };
            if target_node.class != RakuAstClass::ParameterTargetVar {
                return None;
            }
            let declaration = crate::rakuast::annotated_target_declaration(target_node)
                .unwrap_or_else(|| {
                    rakuast(
                        target_declaration(target_node),
                        vec![RakuAstField {
                            name: Some("type"),
                            value: RakuAstFieldValue::Node(explicit_type),
                        }],
                        &target_node.origin,
                    )
                });
            let mut new_target = target_node.clone();
            new_target.fields.push(RakuAstField {
                name: Some("declaration"),
                value: RakuAstFieldValue::Node(declaration),
            });
            let mut param = node.clone();
            for field in &mut param.fields {
                if field.name == Some("target") {
                    field.value =
                        RakuAstFieldValue::Node(Item::rakuast(Box::new(new_target.clone())));
                }
            }
            Some(field_children(&param))
        }
        _ => None,
    }
}

/// The name of an attributive `ParameterTarget::Var` (`$!x`, `&!f`).
// Cost: O(f), f = fields of `target`.
fn attributive_target(target: &RakuAstNode) -> Option<String> {
    target.fields.iter().find_map(|f| match &f.value {
        RakuAstFieldValue::Node(name) if f.name == Some("name") => match name.view() {
            crate::rakuast::ItemView::Str(s) if s.get(1..2) == Some("!") => Some(s.to_string()),
            _ => None,
        },
        _ => None,
    })
}

/// The class of the declaration a `ParameterTarget::Var` visits: an
/// anonymous target (`$`, `@`) declares no name.
// Cost: O(f), f = fields of `target`.
fn target_declaration(target: &RakuAstNode) -> crate::rakuast::RakuAstClass {
    let anonymous = target.fields.iter().any(|f| {
        f.name == Some("name")
            && matches!(&f.value, RakuAstFieldValue::Node(name)
                if matches!(name.view(), crate::rakuast::ItemView::Str(s) if matches!(s, "$" | "@" | "%" | "&")))
    });
    if anonymous {
        crate::rakuast::RakuAstClass::VarDeclarationAnonymous
    } else {
        crate::rakuast::RakuAstClass::VarDeclarationSimple
    }
}

/// `visit-children(&callable)`: call `callable` once with each direct child.
// Cost: O(f + c) plus c calls of the callable, f = fields of the node, c = its
// child nodes.
fn visit_children(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let base = match target.view() {
        ValueView::RakuAst(_) => target.clone(),
        ValueView::Instance { attributes, .. } => attributes.rakuast_base()?,
        _ => return None,
    };
    let ValueView::RakuAst(node) = base.view() else {
        return None;
    };
    let callable = args.first()?;
    for child in children(node) {
        if let Err(e) = interp.call_sub_value(callable.clone(), vec![child]) {
            return Some(Err(e));
        }
    }
    Some(Ok(Value::NIL))
}

/// `DEPARSE(*@roles)`: hand the node and the roles to the deparser routine.
// Cost: O(1) plus the deparser's own cost, linear in the tree it prints.
fn deparse(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    Some(interp.deparse_node(target.clone(), args))
}

/// `Routine.meta-object` of a `RakuAST::Sub` / `Method` / `Submethod`: the
/// routine the unit declares, else (a node a slang built and has not attached
/// yet) the routine the node stands for as a closure of its own, which a tool
/// can call or read the signature of.
// Cost: O(size of the routine node).
pub(super) fn routine_meta_object(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let ValueView::RakuAst(node) = target.view() else {
        return None;
    };
    if let Some(Ok(declared)) = sub_value(interp, target, args, named)
        && !declared.is_nil()
    {
        return Some(Ok(declared));
    }
    Some(routine_stand_in(interp, target, node))
}

/// A routine node's stand-in: the nameless routine it declares, built from the
/// node once (before the declaration runs, or for a thunk that never is one).
// Cost: O(size of the routine node) on the first call, O(1) after.
fn routine_stand_in(
    interp: &mut Interpreter,
    target: &Value,
    node: &crate::rakuast::RakuAstNode,
) -> Result<Value, RuntimeError> {
    // The stand-in is built once per node: a second `meta-object` call answers
    // the object the first one returned, with whatever a `does` mixed into it
    // (#17415).
    if let Some(memo) = target.rakuast_memo_meta_object() {
        return Ok(memo);
    }
    let mut anonymous = node.clone();
    // A `Method::Initializer` thunk is an anonymous method over its body.
    if anonymous.class == crate::rakuast::RakuAstClass::MethodInitializer {
        anonymous.class = crate::rakuast::RakuAstClass::Method;
    }
    // A stand-in before the declaration runs (a slang action at parse time): a
    // nameless routine, which is no `proto`/`multi` candidate of anything.
    anonymous
        .fields
        .retain(|f| f.name != Some("name") && f.name != Some("multiness"));
    anonymous.origin.4 = None;
    let stand_in = interp.eval_rakuast_node(&Value::rakuast(Box::new(anonymous)));
    if let Ok(routine) = &stand_in {
        // Nameless, so it is no declaration of anything, but it answers the
        // name it stands in for (`$method.meta-object.name`, #19949). The name
        // lives in its cell, which the declaration adopts with that name.
        if let Some(cell) = crate::rakuast_model::minted::routine_cell_of(routine) {
            if let Some(name) = crate::rakuast_model::minted::declared_name(node) {
                cell.rename(crate::symbol::Symbol::intern(&name));
            }
            // A `proto` declarator's stand-in is the dispatcher it becomes.
            if crate::rakuast::routine_multiness(node).as_deref() == Some("proto") {
                cell.mark_proto_stand_in();
            }
        }
        target.set_rakuast_memo_meta_object(routine.clone());
        // A declarator's action at parse time: the unit adopts this object
        // (ADR-19903).
        crate::runtime::minted_meta_objects::note_stand_in(routine);
    }
    stand_in
}
