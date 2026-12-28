//! Name resolution of the unit tree `$*CU` answers (#15610).
//!
//! Rakudo resolves every `RakuAST::Lookup` node of a compilation unit against
//! the declarations in scope before the CHECK phase: `Lookup.is-resolved` says
//! whether it found one and `Lookup.resolution` is the declaration. A tool run
//! from `RakuAST::CompUnit.add-check-code` (`static::CLI`'s analysis) reads
//! them. mutsu's tree comes from the unit text and has none, so this pass adds
//! them once, when the tree for `$*CU` is built.
//!
//! The resolution is kept in the node's metadata ([`super::NodeOrigin`]), not in
//! a field: it never shows in a constructor form, a rendering or a lowering, and
//! takes no part in equality.
//!
//! What resolves (as measured under rakudo):
//!
//! - `Var::Lexical` to the `VarDeclaration::Simple` of an enclosing `my`/`our`/
//!   `state` declaration, or the `ParameterTarget::Var` of a parameter. The
//!   resolution is the very declaration `Item` of the tree, so it has the
//!   declaration's identity (`WHICH`, `nqp::objectid`).
//! - an operator (`Infix`, `Prefix`, `Postfix`, the subscripts) and a call of a
//!   core routine to a `Declaration::External::Setting`; a core type to a
//!   `Declaration::External::Constant`. Their `compile-time-value` is looked up
//!   from the interpreter on demand (see `rakuast_node.rs`).
//!
//! - a unit-declared sub to a stub copy of its `RakuAST::Sub` (without the body,
//!   so the tree stays acyclic); a unit-declared package to a
//!   `Declaration::LexicalPackage`; an imported routine to a
//!   `Declaration::Import`. Subs and packages are visible in their whole scope
//!   (they are hoisted), so a use before the declaration resolves too.
//!
//! Everything else (dynamic variables, unknown names) stays unresolved.

use std::collections::{HashMap, HashSet};

mod declared_scope;
pub use declared_scope::{DECLARED_BY, FULL_NAME, declared_lookup};
mod dispatcher;
mod installed;
pub(super) use dispatcher::family_parts as derived_family_parts;
mod outer_call;
mod outer_shape;
mod regex_lookup;
mod scope;
pub(super) use regex_lookup::implicit_lookups;
pub use regex_lookup::regex_with_declarations;
pub use scope::{resolve_lexical, resolve_node_in};

use super::lower::{call_name_str, leaf_str, positional_leaf};
use super::{RakuAstClass as C, RakuAstField, RakuAstFieldValue, RakuAstNode};
use crate::rakuast::{Item, ItemView};

/// The declarations visible at the node being walked, innermost scope last:
/// the declaration node `Item` by the name it declares (`$x`, `@a`).
struct Scopes<'a> {
    /// Whether only the lookups are resolved and every node keeps the shape
    /// `Str.AST` shows (its renderer and `EVAL` read the written form): the
    /// unit tree also gets the nodes rakudo's compiler makes of a role's
    /// header, a variable's `where` and an imported type's name.
    keep_shape: bool,
    /// The type node of the parameter whose target is being walked.
    parameter_type: Option<Item>,
    scopes: Vec<HashMap<String, Item>>,
    /// Whether the unit declares a routine of this name anywhere (routines are
    /// hoisted): a call of it is the unit's, not the setting's.
    declared_routine: &'a dyn Fn(&str) -> bool,
    /// Whether the interpreter knows a routine of this name (an import).
    imported: &'a dyn Fn(&str) -> bool,
    /// Whether the interpreter knows a type of this name (an import).
    imported_type: &'a dyn Fn(&str) -> bool,
    /// Whether an operator routine (`infix:<>>`) is declared by the code around
    /// a tree that is not a whole unit (a slang production's node): the
    /// operator is then that declaration, not the setting's.
    shadowed: &'a dyn Fn(&str) -> bool,
    /// Whether the scope the tree is parsed in (the caller of `Str.AST`)
    /// declares this name, spelled with its sigil.
    outer: &'a dyn Fn(&str) -> bool,
    /// Check a subscripted outer name and report whether it parameterizes a role.
    parameterize_role: &'a dyn Fn(&str) -> bool,
    /// Whether that scope has a sigilless term of a name.
    outer_term: &'a dyn Fn(&str) -> bool,
    /// What the unit's packages hold, by its full name (`M::C`, `M::E::a`).
    installed: HashMap<String, Item>,
    /// The named packages enclosing the node being walked, innermost last.
    packages: Vec<String>,
    /// The declaring node class of each of `packages`.
    package_kinds: Vec<C>,
    /// How many `*` arguments the enclosing thunk has numbered so far.
    whatever_args: Vec<usize>,
    /// Anonymous subsets minted so far, for their internal names.
    anonymous_subsets: usize,
    /// `multi` declarations met so far per routine name: the next one is that
    /// candidate of the name's dispatcher.
    multi_candidates: HashMap<String, usize>,
    /// The routine names (`&infix:<+>`) whose dispatcher a scope (by depth)
    /// already holds: its `proto`, or the proto rakudo derives for a `multi`
    /// once that candidate is complete.
    dispatchers: HashSet<(String, usize)>,
    /// The `multi` declarations being walked whose scope (by depth) has no
    /// dispatcher of their name yet: inside their body the name is the outer
    /// scope's (#17793).
    hidden: Vec<(String, usize)>,
    /// The `multi` candidates of each routine name (`&baz`) the scope being
    /// hoisted declares, body-less, in declaration order: the scope's
    /// dispatcher stub carries them (#17826).
    scope_candidates: HashMap<String, Vec<Item>>,
}

/// What `Str.AST` knows of the names of the scope it is called in.
#[derive(Clone, Copy)]
pub struct Outer<'a> {
    /// Whether the scope declares a name, spelled with its sigil.
    pub declares: &'a dyn Fn(&str) -> bool,
    /// Check a subscripted outer name and report whether it parameterizes a role.
    pub is_role: &'a dyn Fn(&str) -> bool,
    /// Whether the scope has a constant, an enum value or another sigilless
    /// term of a name.
    pub is_term: &'a dyn Fn(&str) -> bool,
}

impl Outer<'_> {
    /// A tree that is no part of a running scope.
    pub(super) const NONE: Outer<'static> = Outer {
        declares: &|_| false,
        is_role: &|_| false,
        is_term: &|_| false,
    };
}

impl Scopes<'_> {
    // Cost: O(d), d = scope depth.
    fn find(&self, name: &str) -> Option<&Item> {
        self.scopes.iter().rev().find_map(|scope| scope.get(name))
    }

    /// The declaration a bare `name` in type position reaches: a constant that
    /// holds a type the interpreter knows by that name (a slang mints one) is
    /// that type.
    // Cost: O(d), d = scope depth, plus the type probe for a constant.
    fn find_type(&self, name: &str) -> Option<&Item> {
        self.find(name).filter(|found| {
            !matches!(found.view(), ItemView::RakuAst(held)
                if held.class == C::VarDeclarationConstant && (self.imported_type)(name))
        })
    }

    // Cost: O(1) amortized.
    fn declare(&mut self, name: String, declaration: Item) {
        if let Some(scope) = self.scopes.last_mut() {
            scope.insert(name, declaration);
        }
    }
}

/// Resolve every lookup of the tree rooted at `node` (`keep_shape`: see
/// [`Scopes`]).
// Cost: O(n * d), n = nodes of the tree, d = scope depth.
pub(super) fn annotate(
    node: &mut RakuAstNode,
    imported: &dyn Fn(&str) -> bool,
    imported_type: &dyn Fn(&str) -> bool,
    outer: Outer,
    keep_shape: bool,
) {
    // The routines this unit declares, not those of the last unit lowered.
    let names = crate::scope::NameScope::default();
    let _unit = super::shadowed_terms::scan(&names, node);
    let declared = |name: &str| super::declared_routines::is_declared(&names, name);
    annotate_with(
        node,
        imported,
        imported_type,
        &|_| false,
        &declared,
        outer,
        keep_shape,
    );
}

/// [`annotate`] for the node a slang production built from the core rule the
/// parser parsed for it (#16888): the operators the surrounding code declares
/// (`shadowed`) are not the setting's.
// Cost: as [`annotate`].
pub(super) fn annotate_production(node: &mut RakuAstNode, shadowed: &dyn Fn(&str) -> bool) {
    annotate_with(
        node,
        shadowed,
        &|_| false,
        shadowed,
        shadowed,
        Outer::NONE,
        false,
    );
}

// Cost: as [`annotate`].
fn annotate_with(
    node: &mut RakuAstNode,
    imported: &dyn Fn(&str) -> bool,
    imported_type: &dyn Fn(&str) -> bool,
    shadowed: &dyn Fn(&str) -> bool,
    declared_routine: &dyn Fn(&str) -> bool,
    outer: Outer,
    keep_shape: bool,
) {
    let mut scopes = Scopes {
        keep_shape,
        parameter_type: None,
        scopes: vec![HashMap::new()],
        declared_routine,
        imported,
        imported_type,
        shadowed,
        outer: outer.declares,
        parameterize_role: outer.is_role,
        outer_term: outer.is_term,
        installed: installed::members(node),
        packages: Vec::new(),
        package_kinds: Vec::new(),
        whatever_args: vec![0],
        anonymous_subsets: 0,
        multi_candidates: HashMap::new(),
        scope_candidates: HashMap::new(),
        dispatchers: HashSet::new(),
        hidden: Vec::new(),
    };
    // The statement list of a unit without its `CompUnit` is a scope too.
    if node.class == C::StatementList {
        hoist(node, &mut scopes);
        attach_scope_candidates(&mut scopes);
    }
    walk(node, &mut scopes);
}

/// Whether entering `class` opens a lexical scope.
// Cost: O(1).
fn opens_scope(class: C) -> bool {
    matches!(
        class,
        C::CompUnit
            | C::Block
            | C::PointyBlock
            | C::Sub
            | C::Method
            | C::Submethod
            | C::Class
            | C::Role
            | C::Grammar
            | C::Module
            | C::Package
    )
}

/// The operand of a `.()` / `.method` postfix that is an argument-less call
/// of a name the unit knows as a type becomes that `Type::Simple`.
// Cost: O(1) plus the type probe.
fn retype_called_operand(node: &mut RakuAstNode, scopes: &Scopes) {
    let Some(field) = node.fields.iter_mut().find(|f| f.name == Some("operand")) else {
        return;
    };
    let RakuAstFieldValue::Node(operand) = &field.value else {
        return;
    };
    let ItemView::RakuAst(held) = operand.view() else {
        return;
    };
    if held.class != C::CallName {
        return;
    }
    let Ok(name) = call_name_str(held) else {
        return;
    };
    let has_args = held.fields.iter().any(|f| {
        f.name == Some("args")
            && matches!(&f.value, RakuAstFieldValue::Node(args)
                if matches!(args.view(), ItemView::RakuAst(a)
                    if a.fields.iter().any(|f| matches!(&f.value, RakuAstFieldValue::List(l) if !l.is_empty()))))
    });
    if has_args
        || scopes.find_type(&name).is_some()
        || crate::core_type_names::contains(&name)
        || !(scopes.imported_type)(&name)
    {
        return;
    }
    let mut typed = super::bareword::simple_type_node(&name);
    typed.origin = held.origin.clone();
    field.value = RakuAstFieldValue::Node(Item::rakuast(Box::new(typed)));
}

// Cost: O(size of the subtree * d).
fn walk(node: &mut RakuAstNode, scopes: &mut Scopes) {
    // A bareword naming a type the unit imported (`Sum` from a `sub EXPORT`)
    // is a `Type::Simple`, as rakudo's parse of the same unit has it; the
    // conversion could not know the import.
    if node.class == C::TermName
        && !scopes.keep_shape
        && let Some(name) = type_node_name(node)
        && scopes.find_type(&name).is_none()
        && !crate::core_type_names::contains(&name)
        && (scopes.imported_type)(&name)
    {
        let mut typed = super::bareword::simple_type_node(&name);
        typed.origin = node.origin.clone();
        *node = typed;
    }
    outer_call::reshape(node, scopes);
    outer_shape::retype(node, scopes);
    // `Tally.({ ... })` on a type a slang minted or the unit imported: the
    // parse read `Tally` as a call, rakudo's tree has the type.
    if node.class == C::ApplyPostfix && !scopes.keep_shape {
        retype_called_operand(node, scopes);
    }
    // A role's body holds its name and signature (the role's own children
    // are its name and that body), as rakudo's tree has them.
    if node.class == C::Role && !scopes.keep_shape {
        move_role_header_into_body(node);
    }
    let opened = opens_scope(node.class);
    let node_class = node.class;
    let hidden_multi = dispatcher::enter_routine(node, scopes);
    if opened {
        scopes.scopes.push(HashMap::new());
        if matches!(node.class, C::Method | C::Submethod) {
            declared_scope::declare_method_specials(scopes);
        }
        hoist(node, scopes);
        attach_scope_candidates(scopes);
    }
    // A method remembers the package that declares it, for `compile-time-value`.
    let package = matches!(
        node.class,
        C::Class | C::Role | C::Grammar | C::Module | C::Package
    )
    .then(|| package_name(node))
    .flatten();
    if matches!(node.class, C::Method | C::Submethod) && !scopes.packages.is_empty() {
        let owner = scopes.packages.join("::");
        // Its implicit invocant is typed by the package's full name, or by
        // `$?CLASS` in a role, as rakudo spells it (`implicit_signature`).
        if !scopes.keep_shape {
            node.origin.3 = Some(owner.clone().into_boxed_str());
        }
        if scopes.package_kinds.last() == Some(&C::Role) {
            node.origin.3 = Some("$?CLASS".into());
        }
        node.origin.2 = Some(Item::str(owner));
    }
    // A `multi sub` remembers which candidate of its name it declares.
    if node.class == C::Sub
        && super::lower::leaf_str(node, "multiness").is_ok_and(|m| m == "multi")
        && let Some(name) = super::declared_routines::declared_by(node)
    {
        let seen = scopes.multi_candidates.entry(name).or_insert(0);
        node.origin.2 = Some(Item::str(format!("multi:{seen}")));
        *seen += 1;
    }
    let named_package = package.is_some();
    if let Some(name) = package {
        scopes.packages.push(name);
        scopes.package_kinds.push(node.class);
        // A package remembers its qualified name, for `compile-time-value`.
        node.origin.2 = Some(Item::str(scopes.packages.join("::")));
    }
    // `*` arguments are numbered within one thunk: a statement, a parameter's
    // `where`, or a side of a short-circuit operator.
    let numbers_whatever = matches!(node.class, C::StatementExpression | C::Parameter)
        || (node.class == C::ApplyInfix && short_circuits(node));
    if numbers_whatever {
        scopes.whatever_args.push(0);
    }
    if node.class == C::WhateverCodeArgument
        && let Some(count) = scopes.whatever_args.last_mut()
    {
        *count += 1;
        node.origin.2 = Some(Item::str(format!("_whatever_arg_{count}")));
    }
    // `my Int $x where P` is a variable of an anonymous subset, as rakudo's tree
    // has it: the declaration's `type` is a `Type::Subset` (`P` over `Int`).
    if node.class == C::VarDeclarationSimple && !scopes.keep_shape {
        refine_with_anonymous_subset(node, scopes);
    }
    let mut parameter_type = (node.class == C::Parameter).then(|| type_field(node));
    for field in &mut node.fields {
        match &mut field.value {
            RakuAstFieldValue::Node(child) if field.name == Some("target") => {
                if let Some(type_node) = &parameter_type
                    && !scopes.keep_shape
                {
                    embed_declaration(child, type_node.as_ref());
                }
                scopes.parameter_type = parameter_type.clone().flatten();
                visit_child(child, scopes);
                scopes.parameter_type = None;
            }
            // The declaration a parameter's target makes carries the type
            // node as resolved, the same node the parameter visits.
            RakuAstFieldValue::Node(child)
                if field.name == Some("type") && parameter_type.is_some() =>
            {
                visit_child(child, scopes);
                parameter_type = Some(Some(child.clone()));
            }
            RakuAstFieldValue::Node(child) => {
                visit_child(child, scopes);
                // A block that is a statement's expression is a block statement.
                if node_class == C::StatementExpression
                    && field.name == Some("expression")
                    && let ItemView::RakuAst(held) = child.view()
                    && matches!(held.class, C::Block | C::PointyBlock)
                {
                    let mut marked = RakuAstNode::clone(held);
                    marked.origin.2 = Some(Item::TRUE);
                    *child = Item::rakuast(Box::new(marked));
                }
                // The body of a conditional or a loop runs in place.
                if matches!(
                    node_class,
                    C::StatementIf
                        | C::StatementUnless
                        | C::StatementElsif
                        | C::StatementWith
                        | C::StatementWithout
                        | C::StatementOrwith
                        | C::StatementLoop
                        | C::StatementLoopWhile
                        | C::StatementLoopUntil
                        | C::StatementLoopRepeatWhile
                        | C::StatementLoopRepeatUntil
                ) && let ItemView::RakuAst(held) = child.view()
                    && held.class == C::Block
                {
                    let mut marked = RakuAstNode::clone(held);
                    marked.origin.2 = Some(Item::str("immediate".to_string()));
                    *child = Item::rakuast(Box::new(marked));
                }
            }
            RakuAstFieldValue::List(items) => {
                for item in items {
                    visit_child(item, scopes);
                }
            }
            _ => {}
        }
    }
    // A routine's parameters remember which routine they belong to, so
    // `Parameter.meta-object` can answer the routine's own `Parameter`.
    if let Some(owner) = parameter_owner(node, scopes) {
        annotate_parameters(node, &owner);
    }
    if numbers_whatever {
        scopes.whatever_args.pop();
    }
    if named_package {
        scopes.packages.pop();
        scopes.package_kinds.pop();
    }
    if opened {
        scopes.scopes.pop();
        let depth = scopes.scopes.len();
        scopes.dispatchers.retain(|(_, at)| *at < depth);
    }
    // The multi is complete: its scope now holds the derived proto.
    if let Some(hidden) = hidden_multi {
        scopes.hidden.pop();
        scopes.dispatchers.insert(hidden);
    }
    // `$!name` answers its attribute's declared type as `return-type`.
    if node.class == C::VarAttribute
        && let Some(name) = leaf(node, "name")
        && let Some(decl) = scopes.find(&format!("attr:{name}"))
        && let ItemView::RakuAst(decl) = decl.view()
    {
        node.origin.2 = Some(return_type(decl));
    }
    regex_lookup::record(node, scopes);
    if let Some(resolution) = resolve(node, scopes) {
        node.origin.2 = Some(resolution);
    }
}

/// Give each dispatcher stub of the scope just hoisted (its `proto`, or the one
/// its first `multi` implies) the scope's candidates of its name, in its
/// metadata: a CHECK-time `compile-time-value` builds the dispatcher from them
/// while the scope has not run (#17826).
// Cost: O(c), c = candidates the scope declares.
fn attach_scope_candidates(scopes: &mut Scopes) {
    let candidates = std::mem::take(&mut scopes.scope_candidates);
    let Some(scope) = scopes.scopes.last_mut() else {
        return;
    };
    for (key, found) in candidates {
        let Some(stub) = scope.get_mut(&key) else {
            continue;
        };
        let ItemView::RakuAst(node) = stub.view() else {
            continue;
        };
        if let Some(derived) = dispatcher::attach_candidates(node, &found) {
            *stub = derived;
            continue;
        }
        if node.class != C::Sub
            || !super::lower::leaf_str(node, "multiness").is_ok_and(|m| m == "proto")
        {
            continue;
        }
        let mut with_candidates = RakuAstNode::clone(node);
        with_candidates.origin.2 = Some(Item::array(found));
        *stub = Item::rakuast(Box::new(with_candidates));
    }
}

/// Register the subs and packages `node`'s own scope declares, before its
/// statements are walked (they are visible from the start of the scope).
// Cost: O(size of the scope's statements, not counting nested scopes).
/// Whether a dispatcher of routine `name` (`&name` = `key`) is visible from
/// outside the innermost scope: an outer scope's declaration, or the
/// setting's routine or operator. A `multi` declared under such a name
/// adds a candidate rather than implying a `proto` of its own.
// Cost: O(d), d = scope depth.
fn outer_dispatcher(name: &str, key: &str, scopes: &Scopes) -> bool {
    let depth = scopes.scopes.len();
    if scopes.scopes[..depth.saturating_sub(1)]
        .iter()
        .any(|scope| scope.contains_key(key))
    {
        return true;
    }
    if crate::builtin_functions::is_builtin_function(name) {
        return true;
    }
    match name.split_once(":<") {
        Some(("infix", op)) => crate::op_names::is_builtin_infix(op.trim_end_matches('>')),
        // Any other operator category: assume the setting has one.
        Some(_) => true,
        None => false,
    }
}

fn hoist(node: &RakuAstNode, scopes: &mut Scopes) {
    for field in &node.fields {
        match &field.value {
            RakuAstFieldValue::Node(child) => hoist_child(child, scopes),
            RakuAstFieldValue::List(items) => {
                for item in items {
                    hoist_child(item, scopes);
                }
            }
            _ => {}
        }
    }
}

// Cost: O(size of the subtree, not counting nested scopes).
fn hoist_child(child: &Item, scopes: &mut Scopes) {
    let ItemView::RakuAst(held) = child.view() else {
        return;
    };
    // A `has` attribute is visible to `$!name` in its class's methods.
    if held.class == C::VarDeclarationSimple
        && leaf(held, "scope").as_deref() == Some("has")
        && let Some(variable) = declared_variable(held)
        && let Some(sigil) = variable.chars().next()
    {
        scopes.declare(
            format!("attr:{sigil}!{}", &variable[sigil.len_utf8()..]),
            child.clone(),
        );
    }
    // `my regex foo` is `&foo`, which a `<foo>` assertion looks up; the
    // assertion's resolution is the whole declaration (its body is inlined).
    if regex_lookup::is_regex_declaration(held.class)
        && let Some(name) = regex_lookup::rule_name(held)
    {
        scopes.declare(
            format!("&{name}"),
            Item::rakuast(Box::new(RakuAstNode::clone(held))),
        );
    }
    // `constant c = 1` is `c` in its scope.
    if held.class == C::VarDeclarationConstant
        && let Some(name) = leaf(held, "name")
    {
        scopes.declare(name, child.clone());
    }
    // A `use` binds what it imports in the pad of the scope it is in:
    // rakudo's resolver finds `&name` (an operator too) there as a
    // `Declaration::Import`.
    if held.class == C::StatementUse {
        for routine in super::use_stmt::recorded_imports(held) {
            let name = format!("&{routine}");
            if let Some(import) =
                declared_scope::declared_by("RakuAST::Declaration::Import", &name, child)
            {
                scopes.declare(name, import);
            }
        }
    }
    // `::T` is the type `T` in the scope of its signature.
    if held.class == C::TypeCapture
        && let Some(name) = type_node_name(held)
    {
        scopes.declare(name, child.clone());
    }
    if matches!(held.class, C::TypeEnum | C::TypeSubset) {
        declared_scope::declare_enum_or_subset(child, held, scopes);
    }
    if let Some(name) = super::declared_routines::declared_by(held)
        && held.class == C::Sub
    {
        let key = format!("&{name}");
        let is_multi = super::lower::leaf_str(held, "multiness").is_ok_and(|m| m == "multi");
        // A `multi` name resolves to its dispatcher, as in rakudo: the explicit
        // `proto` of the scope, or the one the first candidate implies (a
        // `Sub` whose `multiness` is `proto`, whose `compile-time-value` is
        // the dispatcher with every candidate). A later candidate never
        // replaces it; an explicit `proto` replaces an implied one. A name an
        // outer scope or the setting already has a dispatcher for
        // implies none: the candidate itself is the resolution
        // (`multi infix:<+>` in a block).
        let has_dispatcher = is_multi
            && scopes
                .scopes
                .last()
                .is_some_and(|scope| scope.contains_key(&key));
        let outer = is_multi && !has_dispatcher && outer_dispatcher(&name, &key, scopes);
        let implies_proto = is_multi && !has_dispatcher && !outer;
        if is_multi {
            let mut candidate = RakuAstNode::clone(held);
            candidate.fields.retain(|f| f.name != Some("body"));
            scopes
                .scope_candidates
                .entry(key.clone())
                .or_default()
                .push(Item::rakuast(Box::new(candidate)));
        }
        if outer {
            // The scope's candidates join the outer family: rakudo's derived
            // proto holds both (#17826).
            let outer_resolution = dispatcher::outer_resolution(&name, &key, scopes);
            scopes.declare(
                key.clone(),
                dispatcher::derived_family(&key, outer_resolution),
            );
        } else if !has_dispatcher {
            let mut stub = RakuAstNode::clone(held);
            stub.fields.retain(|f| f.name != Some("body"));
            if implies_proto
                && let Some(field) = stub.fields.iter_mut().find(|f| f.name == Some("multiness"))
            {
                field.value = RakuAstFieldValue::Node(Item::str("proto".to_string()));
            }
            scopes.declare(key, Item::rakuast(Box::new(stub)));
        }
    } else if matches!(
        held.class,
        C::Class | C::Role | C::Grammar | C::Module | C::Package
    ) && let Some(name) = package_name(held)
    {
        // The package answers by its full name (`Example::C` in a
        // `unit module Example`), the scope by the name it is written with.
        let full = if scopes.packages.is_empty() {
            name.clone()
        } else {
            format!("{}::{name}", scopes.packages.join("::"))
        };
        // `class A::B` is found through `A`, not as a lexical.
        if !crate::qualified::is_qualified_str(&name)
            && let Some(package) = declared_scope::lexical_package(&name, &full)
        {
            scopes.declare(name, package);
        }
    }
    if !opens_scope(held.class) {
        hoist(held, scopes);
    }
}

/// Replace the `where` of a `VarDeclaration::Simple` and its `type` by an
/// anonymous `Type::Subset` carrying both (internal name in its origin member).
// Cost: O(f), f = fields of the node.
fn refine_with_anonymous_subset(node: &mut RakuAstNode, scopes: &mut Scopes) {
    let Some(at) = node.fields.iter().position(|f| f.name == Some("where")) else {
        return;
    };
    let where_field = node.fields.remove(at);
    let mut subset_fields = vec![RakuAstField {
        name: Some("where"),
        value: where_field.value,
    }];
    if let Some(at) = node.fields.iter().position(|f| f.name == Some("type")) {
        let base = node.fields.remove(at);
        subset_fields.push(RakuAstField {
            name: Some("traits"),
            value: RakuAstFieldValue::List(vec![Item::rakuast(Box::new(RakuAstNode {
                origin: Default::default(),
                class: C::TraitOf,
                fields: vec![RakuAstField {
                    name: None,
                    value: base.value,
                }],
            }))]),
        });
    }
    scopes.anonymous_subsets += 1;
    let mut subset = RakuAstNode {
        origin: Default::default(),
        class: C::TypeSubset,
        fields: subset_fields,
    };
    subset.origin.2 = Some(Item::str(format!(
        "__mutsu_anon_subset_ast_{}",
        scopes.anonymous_subsets
    )));
    // `type` is the first field a declaration lists after its scope.
    let insert_at = node
        .fields
        .iter()
        .position(|f| f.name == Some("desigilname"))
        .unwrap_or(0);
    node.fields.insert(
        insert_at,
        RakuAstField {
            name: Some("type"),
            value: RakuAstFieldValue::Node(Item::rakuast(Box::new(subset))),
        },
    );
}

/// Whether the infix of an `ApplyInfix` is a short-circuit operator, whose
/// sides are thunks of their own.
// Cost: O(f), f = fields of the node.
fn short_circuits(node: &RakuAstNode) -> bool {
    node.fields.iter().any(|f| {
        let RakuAstFieldValue::Node(infix) = &f.value else {
            return false;
        };
        let ItemView::RakuAst(infix) = infix.view() else {
            return false;
        };
        infix.class == C::Infix
            && matches!(
                leaf(infix, "operator").as_deref(),
                Some("&&" | "||" | "//" | "and" | "or" | "andthen" | "orelse")
            )
    })
}

/// Who owns the parameters of `node`: `sub\u{1}NAME` or `method\u{1}OWNER\u{1}NAME`.
// Cost: O(f), f = fields of the node.
fn parameter_owner(node: &RakuAstNode, scopes: &Scopes) -> Option<String> {
    match node.class {
        C::Sub => {
            super::declared_routines::declared_by(node).map(|name| {
                match multi_candidate_index(node) {
                    Some(candidate) => format!("sub\u{1}{name}\u{1}multi:{candidate}"),
                    None => format!("sub\u{1}{name}"),
                }
            })
        }
        C::Method | C::Submethod if !scopes.packages.is_empty() => {
            let name = package_name(node)?;
            Some(format!(
                "method\u{1}{}\u{1}{name}",
                scopes.packages.join("::")
            ))
        }
        _ => None,
    }
}

/// Stamp every parameter of the routine node's signature with its owner and
/// position (`owner\u{1}INDEX`).
// Cost: O(p), p = parameters of the routine.
fn annotate_parameters(node: &mut RakuAstNode, owner: &str) {
    for field in &mut node.fields {
        let RakuAstFieldValue::Node(signature) = &mut field.value else {
            continue;
        };
        let ItemView::RakuAst(held) = signature.view() else {
            continue;
        };
        if held.class != C::Signature {
            continue;
        }
        let mut sig = RakuAstNode::clone(held);
        for sig_field in &mut sig.fields {
            let RakuAstFieldValue::List(items) = &mut sig_field.value else {
                continue;
            };
            for (index, item) in items.iter_mut().enumerate() {
                let ItemView::RakuAst(param) = item.view() else {
                    continue;
                };
                if param.class != C::Parameter {
                    continue;
                }
                let mut marked = RakuAstNode::clone(param);
                marked.origin.2 = Some(Item::str(format!("{owner}\u{1}{index}")));
                *item = Item::rakuast(Box::new(marked));
            }
        }
        *signature = Item::rakuast(Box::new(sig));
    }
}

/// The routine and position a `Parameter` of the unit tree belongs to.
// Cost: O(1).
pub(super) fn parameter_owner_of(node: &RakuAstNode) -> Option<Vec<String>> {
    let tag = node.origin.2.as_ref()?.to_string_value();
    Some(tag.split('\u{1}').map(str::to_string).collect())
}

/// The package and name of a method declared in a named package of the unit
/// tree `$*CU` answers: what `Method.compile-time-value` looks up.
// Cost: O(f), f = fields of the node.
pub(super) fn declared_method(node: &RakuAstNode) -> Option<(String, String)> {
    let owner = node.origin.2.as_ref()?.to_string_value();
    Some((owner, package_name(node)?))
}

/// The identifier a package declaration (`class Bar`) is named by.
// Cost: O(f), f = fields of the node.
pub fn package_name(node: &RakuAstNode) -> Option<String> {
    let field = node.fields.iter().find(|f| f.name == Some("name"))?;
    let RakuAstFieldValue::Node(name) = &field.value else {
        return None;
    };
    let ItemView::RakuAst(name) = name.view() else {
        return None;
    };
    match super::name_parts::name_shape(name) {
        Some(super::name_parts::NameShape::Identifier(name)) => Some(name),
        _ => None,
    }
}

/// Walk a child node `Item` in place, then register it when it declares a
/// variable (so the declarations after it see it, its own initializer does not).
// Cost: O(size of the subtree * d).
fn visit_child(child: &mut Item, scopes: &mut Scopes) {
    let ItemView::RakuAst(held) = child.view() else {
        return;
    };
    let mut node = RakuAstNode::clone(held);
    walk(&mut node, scopes);
    let class = node.class;
    let name = declared_variable(&node);
    // `my \y`, a parameter `\y`: the term `y`.
    let term = matches!(class, C::VarDeclarationTerm | C::ParameterTargetTerm)
        .then(|| type_node_name(&node))
        .flatten();
    *child = Item::rakuast(Box::new(node));
    if let Some(term) = term {
        scopes.declare(term, child.clone());
    }
    if let Some(name) = name
        && matches!(class, C::VarDeclarationSimple | C::ParameterTargetVar)
    {
        // A parameter's type is its own field; its declaration has it.
        let mut declaration = child.clone();
        if class == C::ParameterTargetVar
            && scopes.keep_shape
            && let Some(type_node) = &scopes.parameter_type
        {
            embed_declaration(&mut declaration, Some(type_node));
        }
        scopes.declare(name, declaration);
    }
}

/// The type a declaration's `type` field names (`Int`), if it has one.
// Cost: O(f), f = fields of the node.
fn type_name_of(node: &RakuAstNode) -> Option<String> {
    let field = node.fields.iter().find(|f| f.name == Some("type"))?;
    let RakuAstFieldValue::Node(ty) = &field.value else {
        return None;
    };
    let ItemView::RakuAst(ty) = ty.view() else {
        return None;
    };
    type_node_name(ty)
}

/// The identifier a `Type::Simple`/`Type::Setting` node names; a `Str:D`
/// (`Type::Definedness`) names its base type.
// Cost: O(f), f = fields of the node.
pub fn type_node_name(node: &RakuAstNode) -> Option<String> {
    // An anonymous subset made by [`refine_with_anonymous_subset`].
    if node.class == C::TypeSubset
        && let Some(name) = node.origin.2.as_ref()
    {
        return Some(name.to_string_value());
    }
    if let Some(base) = node.fields.iter().find(|f| f.name == Some("base-type")) {
        let RakuAstFieldValue::Node(base) = &base.value else {
            return None;
        };
        let ItemView::RakuAst(base) = base.view() else {
            return None;
        };
        return type_node_name(base);
    }
    let field = node
        .fields
        .iter()
        .find(|f| f.name == Some("name") || f.name.is_none())?;
    let RakuAstFieldValue::Node(name) = &field.value else {
        return None;
    };
    let ItemView::RakuAst(name) = name.view() else {
        return None;
    };
    match super::name_parts::name_shape(name) {
        Some(super::name_parts::NameShape::Identifier(name)) => Some(name),
        _ => None,
    }
}

/// [`type_node_name`] keeping a parameterization: `Array[Int]` for
/// `Type::Parameterized`, its arguments named the same way.
// Cost: O(size of the type node).
fn type_node_full_name(node: &RakuAstNode) -> Option<String> {
    if node.class != C::TypeParameterized {
        return type_node_name(node);
    }
    let base = type_node_full_name(held_node(node, "base-type")?)?;
    let args = held_node(node, "args")?;
    let mut names = Vec::new();
    for field in &args.fields {
        match &field.value {
            RakuAstFieldValue::List(items) => {
                for item in items {
                    let ItemView::RakuAst(arg) = item.view() else {
                        return None;
                    };
                    names.push(type_node_full_name(arg)?);
                }
            }
            RakuAstFieldValue::Node(item) => {
                let ItemView::RakuAst(arg) = item.view() else {
                    return None;
                };
                names.push(type_node_full_name(arg)?);
            }
            _ => {}
        }
    }
    Some(format!("{base}[{}]", names.join(",")))
}

/// The node held by the named field of `node`.
// Cost: O(f), f = fields of the node.
fn held_node<'a>(node: &'a RakuAstNode, field: &str) -> Option<&'a RakuAstNode> {
    match &node.fields.iter().find(|f| f.name == Some(field))?.value {
        RakuAstFieldValue::Node(v) => match v.view() {
            ItemView::RakuAst(n) => Some(n),
            _ => None,
        },
        _ => None,
    }
}

/// The `type` field of a declaration node, if it has one.
// Cost: O(f), f = fields of the node.
fn type_field(node: &RakuAstNode) -> Option<Item> {
    match &node.fields.iter().find(|f| f.name == Some("type"))?.value {
        RakuAstFieldValue::Node(ty) => Some(ty.clone()),
        _ => None,
    }
}

/// Record the `VarDeclaration::Simple` a `ParameterTarget::Var` declares in its
/// metadata: `ParameterTarget::Var.declaration` answers it, and
/// `compile-time-value` reads the declared type off it. It is built once, so it
/// keeps its identity.
// Cost: O(1).
pub(super) fn embed_declaration(target: &mut Item, type_node: Option<&Item>) {
    let ItemView::RakuAst(held) = target.view() else {
        return;
    };
    let mut node = RakuAstNode::clone(held);
    let Some(name) = leaf(&node, "name") else {
        return;
    };
    let mut chars = name.chars();
    let (Some(sigil), rest) = (chars.next(), chars.as_str()) else {
        return;
    };
    // A twigil (`$*dyn`) sits between the sigil and the name.
    let (twigil, rest) = match rest.chars().next() {
        Some(c) if !c.is_alphanumeric() && c != '_' && c != '-' => (Some(c), &rest[c.len_utf8()..]),
        _ => (None, rest),
    };
    let mut fields = vec![super::view::leaf_field(
        Some("sigil"),
        Item::str(sigil.to_string()),
    )];
    if let Some(twigil) = twigil {
        fields.push(super::view::leaf_field(
            Some("twigil"),
            Item::str(twigil.to_string()),
        ));
    }
    fields.push(super::view::leaf_field(
        Some("desigilname"),
        Item::rakuast(Box::new(super::name_parts::name_from_parts(vec![
            super::name_parts::simple_part(rest),
        ]))),
    ));
    // The constructor's own order (`type` first), which the field lookups of a
    // declaration read. An untyped parameter's implicit `Type::Setting` (`Any`)
    // is the parameter's alone: its declaration has no type, as in rakudo.
    let explicit = type_node
        .filter(|ty| !matches!(ty.view(), ItemView::RakuAst(ty) if ty.class == C::TypeSetting));
    if let Some(ty) = explicit {
        fields.insert(0, super::view::leaf_field(Some("type"), ty.clone()));
    }
    let mut declaration = RakuAstNode {
        origin: Default::default(),
        class: C::VarDeclarationSimple,
        fields,
    };
    // The declaration sits where its target does.
    declaration.origin.0 = node.origin.0.clone();
    node.origin.2 = Some(Item::rakuast(Box::new(declaration)));
    *target = Item::rakuast(Box::new(node));
}

/// The `VarDeclaration::Simple` of a `ParameterTarget::Var` ([`embed_declaration`]).
// Cost: O(1).
pub(super) fn target_declaration(node: &RakuAstNode) -> Option<Item> {
    (node.class == C::ParameterTargetVar)
        .then(|| node.origin.2.clone())
        .flatten()
}

/// `compile-time-value` of a variable declaration: the type of its container
/// (`Any` for an untyped scalar, `Array`, `Hash`, `Callable`, `Array[Int]`, the
/// declared type of a typed scalar).
// Cost: O(f), f = fields of the node.
pub(super) fn declared_type(node: &RakuAstNode) -> Item {
    let sigil_name = match node.class {
        C::ParameterTargetVar => leaf(node, "name"),
        _ => leaf(node, "sigil"),
    };
    let sigil = sigil_name.as_deref().and_then(|s| s.chars().next());
    let explicit = match node.class {
        C::ParameterTargetVar => target_declaration(node).and_then(|d| match d.view() {
            ItemView::RakuAst(d) => type_name_of(d),
            _ => None,
        }),
        _ => type_name_of(node),
    }
    .filter(|t| t != "Any");
    let name = match (sigil, explicit) {
        (Some('@'), Some(t)) if node.class == C::VarDeclarationSimple => format!("Array[{t}]"),
        (Some('@'), _) => "Array".to_string(),
        (Some('%'), Some(t)) if node.class == C::VarDeclarationSimple => format!("Hash[{t}]"),
        (Some('%'), _) => "Hash".to_string(),
        (Some('&'), _) => "Callable".to_string(),
        (_, Some(t)) => t,
        _ => "Any".to_string(),
    };
    Item::package(crate::symbol::Symbol::intern(&name))
}

/// `VarDeclaration::Simple.return-type`: the type of the declared container as
/// rakudo answers it: `Mu` when untyped, the declared type (`Int`, `Str:D`),
/// `Positional`/`Associative` (parameterized by a declared element type) and
/// `Callable` for the sigiled forms.
// Cost: O(f), f = fields of the node.
pub(super) fn return_type(node: &RakuAstNode) -> Item {
    let sigil = leaf(node, "sigil").and_then(|s| s.chars().next());
    let element = declared_type_with_smiley(node);
    let name = match (sigil, element) {
        (Some('@'), Some(t)) => format!("Positional[{t}]"),
        (Some('@'), None) => "Positional".to_string(),
        (Some('%'), element) => match hash_parameters(node, element) {
            Some(parameters) => format!("Associative[{parameters}]"),
            None => "Associative".to_string(),
        },
        (Some('&'), _) => "Callable".to_string(),
        (_, Some(t)) => t,
        _ => "Mu".to_string(),
    };
    Item::package(crate::symbol::Symbol::intern(&name))
}

/// The key type a hash declaration's shape names: `Int` for `my Int %h{Int}`.
// Cost: O(size of the shape).
fn shape_key_name(node: &RakuAstNode) -> Option<String> {
    let shape = held_node(node, "shape")?;
    let statement = shape.fields.iter().find_map(|f| match &f.value {
        RakuAstFieldValue::Node(v) => match v.view() {
            ItemView::RakuAst(n) => Some(n),
            _ => None,
        },
        _ => None,
    })?;
    let expression = held_node(statement, "expression")?;
    type_node_full_name(expression)
}

/// The parameters of a hash declaration's `Associative[..]` / `Hash[..]`:
/// the element type, then the key type of a shape (`Any` stands in for an
/// undeclared element type: `my %h{Int}` is `Hash[Any,Int]`).
// Cost: O(size of the declaration's type and shape).
fn hash_parameters(node: &RakuAstNode, element: Option<String>) -> Option<String> {
    match (element, shape_key_name(node)) {
        (Some(element), Some(key)) => Some(format!("{element},{key}")),
        (None, Some(key)) => Some(format!("Any,{key}")),
        (Some(element), None) => Some(element),
        (None, None) => None,
    }
}

/// The declared type of `node` including a definiteness smiley (`Str:D`).
// Cost: O(f), f = fields of the node.
fn declared_type_with_smiley(node: &RakuAstNode) -> Option<String> {
    let field = node.fields.iter().find(|f| f.name == Some("type"))?;
    let RakuAstFieldValue::Node(ty) = &field.value else {
        return None;
    };
    let ItemView::RakuAst(ty) = ty.view() else {
        return None;
    };
    let base = type_node_full_name(ty)?;
    let smiley = ty
        .fields
        .iter()
        .find(|f| f.name == Some("definite"))
        .and_then(|f| match &f.value {
            RakuAstFieldValue::Node(v) => Some(if v.truthy() { ":D" } else { ":U" }),
            _ => None,
        })
        .unwrap_or("");
    Some(format!("{base}{smiley}"))
}

/// A leaf string of `node`: the named field, else its single positional one
/// (`Var::Lexical.new("$x")`, `Infix.new("+")`).
// Cost: O(f), f = fields of the node.
fn leaf(node: &RakuAstNode, name: &str) -> Option<String> {
    leaf_str(node, name)
        .ok()
        .or_else(|| match positional_leaf(node).ok()?.view() {
            ItemView::Str(s) => Some(s.to_string()),
            _ => None,
        })
}

/// `VarDeclaration::Simple.container-type`: the container class of the
/// sigil (`Array` for `@` and `array` for one of a native type, `Hash` for `%`, `Scalar` otherwise).
// Cost: O(f), f = fields of the node.
pub(super) fn container_type(node: &RakuAstNode) -> Item {
    let element = declared_type_with_smiley(node);
    let name = match (leaf(node, "sigil").as_deref(), element) {
        (Some("@"), Some(t)) if crate::native_types::is_native_type_name(&t) => {
            format!("array[{t}]")
        }
        (Some("@"), Some(t)) => format!("Array[{t}]"),
        (Some("@"), None) => "Array".to_string(),
        (Some("%"), element) => match hash_parameters(node, element) {
            Some(parameters) => format!("Hash[{parameters}]"),
            None => "Hash".to_string(),
        },
        _ => "Scalar".to_string(),
    };
    Item::package(crate::symbol::Symbol::intern(&name))
}

/// The variable (`$x`, `@a`, `&f`) a declaration node declares.
// Cost: O(1).
fn declared_variable(node: &RakuAstNode) -> Option<String> {
    match node.class {
        C::ParameterTargetVar => leaf(node, "name"),
        C::VarDeclarationSimple => {
            let sigil = leaf(node, "sigil")?;
            let field = node.fields.iter().find(|f| f.name == Some("desigilname"))?;
            let RakuAstFieldValue::Node(name) = &field.value else {
                return None;
            };
            let ItemView::RakuAst(name) = name.view() else {
                return None;
            };
            match super::name_parts::name_shape(name) {
                Some(super::name_parts::NameShape::Identifier(name)) => {
                    Some(format!("{sigil}{name}"))
                }
                _ => None,
            }
        }
        _ => None,
    }
}

/// The resolution of the lookup `node`, when it has one.
// Cost: O(d) for a variable, O(1) otherwise.
fn resolve(node: &RakuAstNode, scopes: &Scopes) -> Option<Item> {
    match node.class {
        C::VarLexical => {
            let name = leaf(node, "name")?;
            scopes.find(&name).cloned().or_else(|| match name.as_str() {
                "$_" | "$/" | "$!" => declared_scope::special_variable(&name, scopes.keep_shape),
                // `&say`: a routine of the setting, or one the unit imported.
                _ => {
                    let Some(routine) = name.strip_prefix('&') else {
                        return declared_scope::outer_name(&name, scopes);
                    };
                    if (crate::builtin_functions::is_builtin_function(routine)
                        || crate::op_prec::for_name(routine).is_some())
                        && !(scopes.shadowed)(routine)
                        && !(scopes.keep_shape && declared_scope::user_operator(routine, scopes))
                    {
                        external_setting(routine)
                    } else if (scopes.imported)(routine) {
                        declared_scope::imported_routine(&name, scopes)
                    } else {
                        None
                    }
                }
            })
        }
        C::TermSelf => implicit_variable(C::VarDeclarationImplicitSelf, "self", None),
        C::VarCompilerRoutine => {
            declared_scope::implicit("RakuAST::VarDeclaration::Implicit::Routine", "&?ROUTINE")
        }
        // `$Pkg::x` of the calling scope: the package its path starts at.
        C::VarPackage => {
            let path = type_node_name(node)?;
            let first = path.split("::").next().filter(|first| !first.is_empty())?;
            if let Some(declared) = scopes.find(first) {
                return Some(declared.clone());
            }
            declared_scope::outer_name(first, scopes)
        }
        C::VarCompilerLookup => compiler_constant(&leaf(node, "name")?, scopes),
        C::Infix => {
            let name = format!("infix:<{}>", leaf(node, "operator")?);
            // An operator the unit declares itself is that routine (not yet
            // in the body of the scope's first `multi` of it, #17793).
            if let Some(declared) = scopes.find_visible(&format!("&{name}")) {
                return Some(declared.clone());
            }
            // `…` is another spelling of `...`.
            (!(scopes.shadowed)(&name)).then(|| external_setting(&name.replace('…', "...")))?
        }
        C::Prefix | C::Postfix => {
            let category = if node.class == C::Prefix {
                "prefix"
            } else {
                "postfix"
            };
            let name = format!("{category}:<{}>", leaf(node, "operator")?);
            // An operator the unit declares or imports is that routine.
            if let Some(declared) = scopes.find_visible(&format!("&{name}")) {
                return Some(declared.clone());
            }
            (!(scopes.shadowed)(&name)).then(|| external_setting(&name))?
        }
        C::Assignment => external_setting("infix:<=>"),
        C::Mixin => external_setting(&format!("infix:<{}>", leaf(node, "operator")?)),
        C::PrefixMultislice => external_setting("prefix:<||>"),
        // `$x⁵`; and a vulgar fraction adds its value to the operand.
        C::PostfixPower => external_setting("postfix:<ⁿ>"),
        C::PostfixVulgar => external_setting("infix:<+>"),
        C::CircumfixArrayComposer => external_setting("circumfix:<[ ]>"),
        C::CircumfixHashComposer => external_setting("circumfix:<{ }>"),
        // `@a[0;1]` has an operator of its own.
        C::PostcircumfixArrayIndex if is_multislice(node) => {
            external_setting("postcircumfix:<[; ]>")
        }
        C::PostcircumfixHashIndex if is_multislice(node) => {
            external_setting("postcircumfix:<{; }>")
        }
        C::PostcircumfixArrayIndex => external_setting("postcircumfix:<[ ]>"),
        C::PostcircumfixHashIndex | C::PostcircumfixLiteralHashIndex => {
            external_setting("postcircumfix:<{ }>")
        }
        // `3.&say` calls `&say`.
        C::CallNameAsMethod => {
            let name = call_name_str(node).ok()?;
            if let Some(declared) = scopes.find(&format!("&{name}")) {
                return Some(declared.clone());
            }
            (crate::builtin_functions::is_builtin_function(&name)
                && !(scopes.declared_routine)(&name)
                && !(scopes.shadowed)(&name))
            .then(|| external_setting(&name))?
        }
        // The very subset it declares, for its type.
        C::TypeSubset if node.origin.2.is_none() && type_node_name(node).is_some() => {
            Some(Item::rakuast(Box::new(RakuAstNode::clone(node))))
        }
        // `∅` is a call of `set`.
        C::TermEmptySet => external_setting("set"),
        C::TermRand => external_setting("rand"),
        C::CallName | C::CallNameWithoutParentheses => {
            let name = call_name_str(node).ok()?;
            if let Some(declared) = scopes.find(&format!("&{name}")) {
                return Some(declared.clone());
            }
            if (scopes.declared_routine)(&name) {
                return None;
            }
            // A routine the code around a slang production declares (`sub any`
            // in the block holding EEL's `any(1, 5)`, #16888) is not the
            // setting's.
            if crate::builtin_functions::is_builtin_function(&name) && (scopes.shadowed)(&name) {
                return None;
            }
            if super::declared_routines::is_user_call(node) {
                return declared_scope::imported_routine(&format!("&{name}"), scopes);
            }
            // `take`, `emit` and `await` are routines of the setting that mutsu
            // parses as statements, `EVAL` one it compiles as a form of its own.
            let statement_routine = matches!(
                name.as_str(),
                "take" | "take-rw" | "emit" | "await" | "return" | "return-rw"
            ) || matches!(name.as_str(), "EVAL" | "EVALFILE");
            if !statement_routine && !crate::builtin_functions::is_builtin_function(&name) {
                return (scopes.imported)(&name)
                    .then(|| declared_scope::imported_routine(&format!("&{name}"), scopes))
                    .flatten();
            }
            external_setting(&name)
        }
        // `True`, `Less`, ... : a core enum value, a symbol of the setting.
        C::TermEnum => external(
            "RakuAST::Declaration::External::Setting",
            &type_node_name(node).or_else(|| leaf(node, "name"))?,
        ),
        // `now`, `time`: the setting's `term:<now>` routine, unless the unit
        // declares that term itself.
        C::TermNamed => {
            let name = format!("term:<{}>", positional_leaf(node).ok()?.to_string_value());
            if let Some(declared) = scopes.find(&format!("&{name}")) {
                return Some(declared.clone());
            }
            (!(scopes.shadowed)(&name)).then(|| external_setting(&name))?
        }
        // `pi`, `Empty`, `IterationEnd`: a term of the setting, unless the unit
        // declares the name itself.
        C::TermName => {
            if let Some(package) = outer_shape::stash_package(node) {
                return declared_scope::stash_owner(&package, scopes);
            }
            let name = type_node_name(node).or_else(|| leaf(node, "name"))?;
            if let Some(declared) = scopes.find(name.trim_end_matches("::")) {
                return Some(declared.clone());
            }
            if let Some(member) = installed::find(&name, scopes) {
                return Some(member);
            }
            if super::core_term_names::kind(&name).is_some() && !(scopes.shadowed)(&name) {
                // `Bool::True` is found through its package.
                if crate::qualified::is_qualified_str(&name) {
                    return declared_scope::outer_type(&name);
                }
                return external("RakuAST::Declaration::External::Setting", &name);
            }
            declared_scope::outer_name(&name, scopes)
        }
        C::TypeSimple | C::TypeSetting => {
            let name = type_node_name(node)?;
            if let Some(package) = scopes.find_type(&name) {
                return Some(package.clone());
            }
            if let Some(member) = installed::find(&name, scopes) {
                return Some(member);
            }
            // `CORE::Int` names the setting's own `Int`: the same external constant.
            if let Some(bare) = name.strip_prefix("CORE::")
                && !crate::qualified::is_qualified_str(bare)
                && crate::core_type_names::contains(bare)
            {
                return external("RakuAST::Declaration::External::Constant", bare);
            }
            if !crate::core_type_names::contains(&name) {
                if (scopes.outer)(&name) || scopes.keep_shape && (scopes.imported_type)(&name) {
                    return declared_scope::outer_type(&name);
                }
                return (scopes.imported_type)(&name)
                    .then(|| external("RakuAST::Declaration::Import", &name))
                    .flatten();
            }
            // A multi-part name (`RakuAST::Lookup`, `X::AdHoc`) is found through its
            // package, not as one lexical of the setting: a resolved constant.
            if crate::qualified::is_qualified_str(&name) {
                return Some(Item::rakuast(Box::new(RakuAstNode {
                    origin: Default::default(),
                    class: C::DeclarationResolvedConstant,
                    fields: vec![RakuAstField {
                        name: Some("compile-time-value"),
                        value: RakuAstFieldValue::Node(Item::package(
                            crate::symbol::Symbol::intern(&name),
                        )),
                    }],
                })));
            }
            external("RakuAST::Declaration::External::Constant", &name)
        }
        _ => None,
    }
}

/// The declaration of a variable a scope declares by itself (`self`,
/// `$?CLASS`), with its value where it has one.
// Cost: O(k), k = length of the name.
fn implicit_variable(class: C, name: &str, value: Option<Item>) -> Option<Item> {
    let field = |name, item| RakuAstField {
        name: Some(name),
        value: RakuAstFieldValue::Node(item),
    };
    let mut fields = vec![field("name", Item::str(name.to_string()))];
    fields.extend(value.map(|value| field("value", value)));
    Some(Item::rakuast(Box::new(RakuAstNode {
        origin: Default::default(),
        class,
        fields,
    })))
}

/// The resolution of a compiler constant: `$?CLASS`, `$?ROLE` and `$?PACKAGE`
/// are the enclosing package's, `$?BITS` and `$?NL` the setting's.
// Cost: O(d), d = enclosing packages.
fn compiler_constant(name: &str, scopes: &Scopes) -> Option<Item> {
    let innermost = |wanted: &[C]| {
        let at = scopes
            .package_kinds
            .iter()
            .rposition(|kind| wanted.contains(kind));
        at.map(|at| at + 1)
    };
    let depth = match name {
        "$?PACKAGE" if scopes.packages.is_empty() => {
            return external("RakuAST::Declaration::External", name);
        }
        "$?PACKAGE" => scopes.packages.len(),
        "$?CLASS" => {
            let depth = innermost(&[C::Class, C::Grammar, C::Role])?;
            // The class a role is composed into is a parameter of the role.
            if scopes.package_kinds[depth - 1] == C::Role {
                return Some(super::implicit_signature::generic_class());
            }
            depth
        }
        "$?ROLE" => innermost(&[C::Role])?,
        "$?MODULE" => innermost(&[C::Module])?,
        "$?BITS" | "$?NL" => return external("RakuAST::Declaration::External::Setting", name),
        _ => return None,
    };
    let package = crate::symbol::Symbol::intern(&scopes.packages[..depth].join("::"));
    let value = Item::package(package);
    implicit_variable(C::VarDeclarationImplicitConstant, name, Some(value))
}

/// Whether the subscript `node` holds more than one dimension (`[0;1]`).
// Cost: O(f), f = fields of the node.
fn is_multislice(node: &RakuAstNode) -> bool {
    held_node(node, "index").is_some_and(|index| {
        let dimensions = index.fields.iter().map(|f| match &f.value {
            RakuAstFieldValue::List(items) => items.len(),
            _ => 1,
        });
        dimensions.sum::<usize>() > 1
    })
}

/// A core routine's `Declaration::External::Setting`, named by its lexical name
/// without the sigil (`infix:<+>`, `say`).
// Cost: O(1).
fn external_setting(name: &str) -> Option<Item> {
    // rakudo spells an operator whose name holds an angle bracket with
    // French quotes: `&infix:«<=»`, but `&infix:<+>`.
    let name = match name.split_once(":<") {
        Some((category, rest)) => match rest.strip_suffix('>') {
            Some(op) if op.contains(['<', '>']) => format!("{category}:«{op}»"),
            _ => name.to_string(),
        },
        None => name.to_string(),
    };
    external(
        "RakuAST::Declaration::External::Setting",
        &format!("&{name}"),
    )
}

/// An external declaration of the given class; its `compile-time-value` is
/// read lazily from the interpreter.
// Cost: O(1).
pub(super) fn external(class: &str, lexical_name: &str) -> Option<Item> {
    Item::make_instance(
        crate::symbol::Symbol::intern(class),
        vec![(
            "lexical-name".to_string(),
            Item::str(lexical_name.to_string()),
        )],
    )
}

/// Which candidate of its name's dispatcher a `multi sub` node declares.
// Cost: O(1).
pub(super) fn multi_candidate_index(node: &RakuAstNode) -> Option<usize> {
    node.origin
        .2
        .as_ref()?
        .to_string_value()
        .strip_prefix("multi:")?
        .parse()
        .ok()
}

/// The qualified name of a package declaration of the unit tree `$*CU` answers.
// Cost: O(1).
pub(super) fn package_qualified_name(node: &RakuAstNode) -> Option<String> {
    matches!(
        node.class,
        C::Class | C::Role | C::Grammar | C::Module | C::Package
    )
    .then(|| node.origin.2.as_ref().map(|n| n.to_string_value()))
    .flatten()
}

/// Move a `Role`'s `parameterization` signature, behind its name, into its
/// `RoleBody` (the hidden `name` and `signature` fields rakudo's body holds).
// Cost: O(f), f = fields of the role and its body.
fn move_role_header_into_body(role: &mut RakuAstNode) {
    let name = role
        .fields
        .iter()
        .find(|f| f.name == Some("name"))
        .map(|f| f.value.clone());
    let signature = role
        .fields
        .iter()
        .position(|f| f.name == Some("parameterization"))
        .map(|at| role.fields.remove(at).value);
    let Some(body_field) = role.fields.iter_mut().find(|f| f.name == Some("body")) else {
        return;
    };
    let RakuAstFieldValue::Node(body) = &body_field.value else {
        return;
    };
    let ItemView::RakuAst(held) = body.view() else {
        return;
    };
    if held.class != C::RoleBody {
        return;
    }
    let mut body_node = RakuAstNode::clone(held);
    let mut header = Vec::new();
    if let Some(value) = name {
        header.push(RakuAstField {
            name: Some("name"),
            value,
        });
    }
    // A role without parameters still has an (empty) signature.
    let value = signature.unwrap_or_else(|| {
        RakuAstFieldValue::Node(Item::rakuast(Box::new(RakuAstNode {
            origin: Default::default(),
            class: C::Signature,
            fields: vec![RakuAstField {
                name: Some("parameters"),
                value: RakuAstFieldValue::List(Vec::new()),
            }],
        })))
    });
    header.push(RakuAstField {
        name: Some("signature"),
        value,
    });
    body_node = super::role_implicit::add(body_node);
    header.append(&mut body_node.fields);
    body_node.fields = header;
    body_field.value = RakuAstFieldValue::Node(Item::rakuast(Box::new(body_node)));
}

/// The variable (`$x`, `@a`) a declaration node declares.
// Cost: O(f), f = fields of the node.
pub(super) fn declared_variable_name(node: &RakuAstNode) -> Option<String> {
    declared_variable(node)
}

/// A leaf string of `node` (see `leaf`).
// Cost: O(f), f = fields of the node.
pub(super) fn leaf_of(node: &RakuAstNode, name: &str) -> Option<String> {
    leaf(node, name)
}

/// Whether a call node is one `resolve` leaves unresolved only because no import
/// of its name was visible yet.
// Cost: O(1).
fn deferrable_call(node: &RakuAstNode) -> Option<String> {
    if !matches!(node.class, C::CallName | C::CallNameWithoutParentheses) || node.origin.2.is_some()
    {
        return None;
    }
    let name = call_name_str(node).ok()?;
    // `declared_routines` is no help here: it describes the unit lowered last,
    // which by now may be a module loaded after this tree was built.
    let plain = !super::declared_routines::is_user_call(node)
        && !crate::builtin_functions::is_builtin_function(&name);
    plain.then_some(name)
}

/// The names of the calls under `node` that carry no resolution and could still
/// resolve to a routine the unit imports later.
// Cost: O(n), n = nodes of the subtree.
pub(super) fn unresolved_call_names(node: &RakuAstNode, out: &mut Vec<String>) {
    if let Some(name) = deferrable_call(node) {
        out.push(name);
    }
    for field in &node.fields {
        let children: &[Item] = match &field.value {
            RakuAstFieldValue::Node(value) => std::slice::from_ref(value),
            RakuAstFieldValue::List(values) => values,
            RakuAstFieldValue::Adverb(_) => continue,
        };
        for child in children {
            if let ItemView::RakuAst(held) = child.view() {
                unresolved_call_names(held, out);
            }
        }
    }
}

/// The `Declaration::Import` of a call whose name the unit imported after its
/// tree was built ([`crate::unit_source_text::publish_late_imports`]).
// Cost: O(1).
pub(super) fn late_resolution(node: &RakuAstNode) -> Option<Item> {
    let name = deferrable_call(node)?;
    crate::unit_source_text::is_late_import(&name)
        .then(|| external("RakuAST::Declaration::Import", &format!("&{name}")))
        .flatten()
}
