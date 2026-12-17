//! The tree helpers rakudo 2026.09 gives every `RakuAST::Node`: `map`, `grep`
//! and `first` (`src/core.c/RakuAST/Fixups.rakumod`) and `find-nodes`
//! (`src/Raku/ast/base.rakumod`).
//!
//! `map` / `grep` / `first` walk the descendants of a node through
//! `visit-children`, each node before its children (pre-order) or, with
//! `:depth-first`, after them (post-order); the node itself is not visited.
//! `find-nodes` walks breadth first, a queue of nodes whose children it
//! visits in turn, and can stop the descent below a node (`:stopper`).
//!
//! `parent($generation)` answers from the lineage the three walks keep while
//! they call back: rakudo's `@*LINEAGE`, the visited node's ancestors nearest
//! first, without the node the walk started from. Outside those walks, and in
//! `find-nodes`, there is none and `parent` answers `Nil`.

use crate::value::ItemValueExt;
use std::collections::VecDeque;

use super::super::{Handler, MethodRow, Named, RowFlags};
use super::rakuast_node::children;
use super::rakuast_visit::native_node;
use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};

pub(super) static ROWS: &[MethodRow] = &[
    MethodRow {
        owner: "RakuAST::Node",
        name: "map",
        arity: 1,
        handler: Handler::Interp(map),
        flags: RowFlags::OWNER_ONLY,
        named: &["depth-first"],
    },
    MethodRow {
        owner: "RakuAST::Node",
        name: "grep",
        arity: 1,
        handler: Handler::Interp(grep),
        flags: RowFlags::OWNER_ONLY,
        named: &["depth-first", "k", "kv", "p"],
    },
    MethodRow {
        owner: "RakuAST::Node",
        name: "first",
        arity: 1,
        handler: Handler::Interp(first),
        flags: RowFlags::OWNER_ONLY,
        named: &["depth-first", "end"],
    },
    MethodRow {
        owner: "RakuAST::Node",
        name: "find-nodes",
        arity: 1,
        handler: Handler::Interp(find_nodes),
        flags: RowFlags::OWNER_ONLY,
        named: &["condition", "stopper"],
    },
    MethodRow {
        owner: "RakuAST::Node",
        name: "literalize",
        arity: 0,
        handler: Handler::Interp(literalize),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    MethodRow {
        owner: "RakuAST::Node",
        name: "parent",
        arity: 0,
        handler: Handler::Interp(parent),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    MethodRow {
        owner: "RakuAST::Node",
        name: "parent",
        arity: 1,
        handler: Handler::Interp(parent),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
];

thread_local! {
    /// The lineage of the node each running `map` / `grep` / `first` walk is
    /// visiting, innermost walk last: ancestors nearest first.
    static LINEAGES: std::cell::RefCell<Vec<Vec<Value>>> = const { std::cell::RefCell::new(Vec::new()) };
}

/// Pops the walk's lineage frame however the walk ends.
struct LineageFrame;

impl LineageFrame {
    // Cost: O(1).
    fn enter() -> Self {
        LINEAGES.with(|l| l.borrow_mut().push(Vec::new()));
        LineageFrame
    }

    // Cost: O(d), d = depth of the visited node.
    fn set(&self, path: &[Value]) {
        LINEAGES.with(|l| {
            if let Some(top) = l.borrow_mut().last_mut() {
                top.clear();
                top.extend(path.iter().rev().cloned());
            }
        });
    }
}

impl Drop for LineageFrame {
    fn drop(&mut self) {
        LINEAGES.with(|l| {
            l.borrow_mut().pop();
        });
    }
}

/// `literalize`: the value of a node that is a constant (a literal, or a core
/// operator applied to constants), else the `RakuAST::Node::CannotLiteralize`
/// type object, which rakudo answers without throwing. `[...]` literalizes to
/// a `List`.
// Cost: O(n) in the size of the node plus the evaluation of the constant.
fn literalize(
    interp: &mut Interpreter,
    target: &Value,
    _args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let base = native_node(target)?;
    let ValueView::RakuAst(node) = base.view() else {
        return None;
    };
    let cannot = Value::package(Symbol::intern("RakuAST::Node::CannotLiteralize"));
    // A block literalizes as the `Map` its statements' literal values build
    // (`{ 1, 2 }` is `Map.new(("1" => 2))`; an odd count dies as `Map.new` does).
    if let Some(exprs) = crate::rakuast_model::literalize::block_expressions(node) {
        let mut flat = Vec::new();
        for expr in exprs {
            let expr = Value::rakuast(Box::new(expr.clone()));
            if !matches!(expr.view(), ValueView::RakuAst(n) if crate::rakuast_model::literalize::is_constant(n))
            {
                return Some(Ok(cannot));
            }
            match literal_of(interp, &expr) {
                Some(v) => flatten_literal(v, &mut flat),
                None => return Some(Ok(cannot)),
            }
        }
        // A key without a value dies as `Map.new` should (a Pair is complete).
        let mut loose = 0usize;
        for item in &flat {
            if !matches!(item.view(), ValueView::Pair(..) | ValueView::ValuePair(..)) {
                loose += 1;
            }
        }
        if loose % 2 == 1 {
            return Some(Err(crate::builtins::map_hash_coerce::odd_number_error(
                flat.len(),
                flat.last(),
            )));
        }
        return Some(interp.call_method_with_values(
            Value::package(Symbol::intern("Map")),
            "new",
            flat,
        ));
    }
    if !crate::rakuast_model::literalize::is_constant(node) {
        return Some(Ok(cannot));
    }
    Some(Ok(literal_of(interp, &base).unwrap_or(cannot)))
}

/// `value` with every nested list spliced in, as `Map.new(|$list)` flattens.
// Cost: O(n), n = size of the value.
fn flatten_literal(value: Value, out: &mut Vec<Value>) {
    match value.view() {
        ValueView::Array(items, _) => {
            for item in items.iter() {
                flatten_literal(item.clone(), out);
            }
        }
        _ => out.push(value),
    }
}

/// The literal value of the constant node `base`. Rakudo literalizes a
/// `[ EXPR ]` as the literal of `EXPR` (so `[1]` is `1`, `[[1], 2]` is
/// `(1, 2)` and `[]` an empty `List`) and a comma list as the `List` of its
/// literalized operands; any other constant is evaluated, a hash becoming a
/// `Map` and an array a `List` ([`literal_value`]). `None` when the constant
/// cannot be evaluated.
// Cost: O(n) in the size of the node plus the evaluation of its leaves.
fn literal_of(interp: &mut Interpreter, base: &Value) -> Option<Value> {
    use crate::rakuast_model::literalize::{self as lit, ListShape};
    if let ValueView::RakuAst(node) = base.view() {
        match lit::list_shape(node) {
            ListShape::Items(items) => {
                let values: Option<Vec<Value>> = items
                    .iter()
                    .map(|item| literal_of(interp, &item.to_value()))
                    .collect();
                return Some(Value::array(values?));
            }
            ListShape::Single(inner) => return literal_of(interp, &inner.to_value()),
            ListShape::Other => {}
        }
        // A hash composer of fat arrows literalizes entry by entry, so a value
        // keeps its own literal rule (`{a => [1]}` holds `1`).
        if let Some(entries) = lit::hash_composer_entries(node) {
            let mut map = crate::value::ValueMap::default();
            for (key, value_node) in entries {
                map.insert(key, literal_of(interp, &value_node.to_value())?);
            }
            return crate::builtins::map_hash_coerce::to_map(Value::hash(map)).ok();
        }
        let value = interp.eval_rakuast_node(base).ok()?;
        if lit::is_hash_composer(node) && !matches!(value.view(), ValueView::Hash(_)) {
            return None;
        }
        return Some(literal_value(value));
    }
    None
}

/// The value of a constant as `literalize` answers it: a hash anywhere in it
/// is a `Map` and an array a `List` (rakudo: `{a => {b => 1}}` is
/// `Map.new((:a(Map.new((:b(1))))))`, `{a => [1, {b => 2}]}` holds
/// `(1, Map.new((:b(2))))`).
// Cost: O(n), n = size of the value.
fn literal_value(value: Value) -> Value {
    match value.view() {
        ValueView::Hash(map) => {
            let deep: crate::value::ValueMap = map
                .iter()
                .map(|(k, v)| (k.clone(), literal_value(v.clone().deitemize_element())))
                .collect();
            crate::builtins::map_hash_coerce::to_map(Value::hash(deep)).unwrap_or(value)
        }
        ValueView::Array(items, _) => {
            Value::array(items.iter().cloned().map(literal_value).collect())
        }
        _ => value,
    }
}

/// `parent($generation = 0)`: the ancestor of the node a walk is visiting that
/// many generations up (0 is its parent), or `Nil` beyond the top or outside a
/// walk.
// Cost: O(1).
fn parent(
    _interp: &mut Interpreter,
    _target: &Value,
    args: &[Value],
    _named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let generation = match args.first() {
        None => 0,
        Some(g) => match g.view() {
            ValueView::Int(i) if i >= 0 => i as usize,
            _ => return Some(Ok(Value::NIL)),
        },
    };
    let found = LINEAGES.with(|l| {
        l.borrow()
            .last()
            .and_then(|lineage| lineage.get(generation).cloned())
    });
    Some(Ok(found.unwrap_or(Value::NIL)))
}

/// The most nodes one walk visits before it gives up, as `visit` does.
const MAX_WALK_NODES: usize = 1_000_000;

/// One step of a walk: a node to visit at a depth, and whether its children
/// have been put on the stack already (the second visit of a post-order walk).
enum Step {
    Enter(Value, usize),
    Leave(Value, usize),
}

/// The children of a node value, a subclass or mixin answering through the
/// native node it carries.
// Cost: O(c), c = children of the node.
fn node_children(value: &Value) -> Option<Vec<Value>> {
    let base = native_node(value)?;
    let ValueView::RakuAst(node) = base.view() else {
        return None;
    };
    Some(children(node))
}

/// Walk the descendants of `root` in pre-order, or in post-order when
/// `post_order`, calling `visit` on each until it answers `true` (stop). The
/// visited node's lineage is what `parent` answers while `visit` runs.
// Cost: O(n * d + v), n = descendants of `root`, d = their depth, v = the work
// of `visit`.
fn walk(
    interp: &mut Interpreter,
    root: &Value,
    post_order: bool,
    mut visit: impl FnMut(&mut Interpreter, &Value) -> Result<bool, RuntimeError>,
) -> Option<Result<(), RuntimeError>> {
    let mut stack: Vec<Step> = node_children(root)?
        .into_iter()
        .rev()
        .map(|child| Step::Enter(child, 0))
        .collect();
    let frame = LineageFrame::enter();
    // The ancestors of the node being entered, outermost first.
    let mut path: Vec<Value> = Vec::new();
    let mut visited = 0usize;
    while let Some(step) = stack.pop() {
        let value = match step {
            Step::Leave(value, depth) => {
                path.truncate(depth);
                value
            }
            Step::Enter(value, depth) => {
                visited += 1;
                if visited > MAX_WALK_NODES {
                    return Some(Err(too_many()));
                }
                path.truncate(depth);
                let below = node_children(&value).unwrap_or_default();
                if post_order {
                    path.push(value.clone());
                    stack.push(Step::Leave(value, depth));
                    stack.extend(
                        below
                            .into_iter()
                            .rev()
                            .map(|child| Step::Enter(child, depth + 1)),
                    );
                    continue;
                }
                stack.extend(
                    below
                        .into_iter()
                        .rev()
                        .map(|child| Step::Enter(child, depth + 1)),
                );
                value
            }
        };
        frame.set(&path);
        if !post_order {
            // The node's children are entered below it.
            path.push(value.clone());
        }
        match visit(interp, &value) {
            Ok(true) => break,
            Ok(false) => {}
            Err(error) => return Some(Err(error)),
        }
    }
    Some(Ok(()))
}

/// Whether `value` is a concrete object rather than a type object (`Mu`,
/// `RakuAST::Block`) or `Nil`.
// Cost: O(1).
fn concrete(value: &Value) -> bool {
    !value.is_nil() && !matches!(value.view(), ValueView::Package(_))
}

fn too_many() -> RuntimeError {
    RuntimeError::new("RakuAST: a tree walk exceeds one million nodes")
}

fn flag(named: &Named<'_>, name: &str) -> bool {
    named.get(name).is_some_and(Value::truthy)
}

/// `map(&mapper, :depth-first)`: the mapper's result for each descendant, a
/// `Slip` flattened into the result and `Empty` dropped.
// Cost: O(n + m), n = descendants, m = the work of the mapper over them.
fn map(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let mapper = args.first()?.clone();
    let mut out = Vec::new();
    let walked = walk(
        interp,
        target,
        flag(&named, "depth-first"),
        |interp, node| {
            let result = interp.call_sub_value(mapper.clone(), vec![node.clone()])?;
            match result.view() {
                ValueView::Slip(items) => out.extend(items.iter().cloned()),
                _ => out.push(result),
            }
            Ok(false)
        },
    )?;
    Some(walked.map(|()| Value::seq(out)))
}

/// `grep($test, :depth-first, :k, :kv, :p)`: the descendants `$test`
/// smartmatches, or their indexes among the matches (`:k`), both (`:kv`) or
/// index => node pairs (`:p`).
// Cost: O(n + t), n = descendants, t = the work of the test over them.
fn grep(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let test = args.first()?.clone();
    let (k, kv, p) = (flag(&named, "k"), flag(&named, "kv"), flag(&named, "p"));
    let mut out = Vec::new();
    let mut index = 0i64;
    let walked = walk(
        interp,
        target,
        flag(&named, "depth-first"),
        |interp, node| {
            if interp.smart_match(node, &test) {
                if k {
                    out.push(Value::int(index));
                } else if kv {
                    out.push(Value::int(index));
                    out.push(node.clone());
                } else if p {
                    out.push(Value::value_pair(Value::int(index), node.clone()));
                } else {
                    out.push(node.clone());
                }
                index += 1;
            }
            Ok(false)
        },
    )?;
    Some(walked.map(|()| Value::seq(out)))
}

/// `first($test, :end, :depth-first)`: the first descendant `$test`
/// smartmatches, or the last one with `:end`; `Nil` when none does.
// Cost: O(n + t), n = descendants walked, t = the work of the test over them.
fn first(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let test = args.first()?.clone();
    let end = flag(&named, "end");
    let mut found = Value::NIL;
    let walked = walk(
        interp,
        target,
        flag(&named, "depth-first"),
        |interp, node| {
            if interp.smart_match(node, &test) {
                found = node.clone();
                return Ok(!end);
            }
            Ok(false)
        },
    )?;
    Some(walked.map(|()| found))
}

/// `find-nodes($type, :condition, :stopper)`: the descendants of type
/// `$type` (that satisfy `:condition`), breadth first. A code `:stopper`
/// that answers true skips a node and everything below it; a type
/// `:stopper` keeps a matching node but does not look below it.
// Cost: O(n + c), n = descendants walked, c = the work of the condition and
// stopper over them.
fn find_nodes(
    interp: &mut Interpreter,
    target: &Value,
    args: &[Value],
    named: Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    let wanted = args.first()?.clone();
    let condition = named.get("condition").filter(|c| concrete(c)).cloned();
    let stopper = named.get("stopper").cloned();
    let code_stopper = stopper.as_ref().is_some_and(concrete);
    let mut queue = VecDeque::from([target.clone()]);
    let mut out = Vec::new();
    let mut visited = 0usize;
    while let Some(parent) = queue.pop_front() {
        for node in node_children(&parent).unwrap_or_default() {
            visited += 1;
            if visited > MAX_WALK_NODES {
                return Some(Err(too_many()));
            }
            if code_stopper && let Some(stopper) = &stopper {
                match interp.call_sub_value(stopper.clone(), vec![node.clone()]) {
                    Ok(stop) if stop.truthy() => continue,
                    Ok(_) => {}
                    Err(error) => return Some(Err(error)),
                }
            }
            if interp.smart_match(&node, &wanted) {
                let keep = match &condition {
                    Some(condition) => {
                        match interp.call_sub_value(condition.clone(), vec![node.clone()]) {
                            Ok(keep) => keep.truthy(),
                            Err(error) => return Some(Err(error)),
                        }
                    }
                    None => true,
                };
                if keep {
                    out.push(node.clone());
                }
            }
            let stops_here = !code_stopper
                && stopper
                    .as_ref()
                    .is_some_and(|stopper| interp.smart_match(&node, stopper));
            if !stops_here {
                queue.push_back(node);
            }
        }
    }
    Some(Ok(Value::array(out)))
}
