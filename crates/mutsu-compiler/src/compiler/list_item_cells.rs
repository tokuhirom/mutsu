//! A list a program writes the items of: the source of a `for` loop
//! (`.++ for @a.rotate(1)`, `.++ for @a.map({ $_ })`) or the target of a
//! subscript used as an lvalue (`@a.skip(1)[0] = 9`).
//!
//! In rakudo every method that hands an element out hands out its container,
//! so such a write reaches the array. Most of mutsu's rows for these methods take
//! the elements' values, which is all a reader needs. For a write the
//! list is rewritten to run the same methods over the element containers:
//!
//! * the array at the bottom of the chain is read as `@a.values`, whose items
//!   are the containers, and the methods in between keep the items they get;
//! * a `.map` block whose value is a container (`$_`, `.value`, an element)
//!   answers a one-item list literal of it, slipped: a list literal holds the
//!   container of a variable (#23107), where a block's value is decontainerized.
//!
//! An object may have a `.map` of its own, which takes the block's value for what
//! it is. Where the invocant is not known to be a list, the call carries the
//! block as written beside the rewritten one ([`own_map_blocks`]), and the run
//! time picks.
//!
//! The walks below follow one path (a method chain, a block's value position)
//! and rebuild it, which `ast_visit`'s every-child recursion cannot express.

use super::deferred_slip::slip_operand;
use crate::ast::{ContextKind, Expr, ParamDef, RoutineDeclarator, Stmt};
use crate::ast_visit::{Visit, walk_expr, walk_stmt};
use crate::opcode::HeldCells;
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

/// The runtime routine answering the element containers of an Array, as a lazy
/// `.values` does, and any other value itself: `.sort` on a native array has to
/// answer a native array.
const CELLS: &str = "__mutsu_array_cells";
/// [`CELLS`], as a List.
const CELL_LIST: &str = "__mutsu_array_cell_list";
/// The runtime routine answering the items of a list in containers of their own.
const COPIES: &str = "__mutsu_item_copies";
/// `(by, list)`: the items of `list`, or copies of them ([`COPIES`]) when the
/// routine `by` maps an item to its key instead of comparing two.
const SORTED_ITEMS: &str = "__mutsu_sorted_items";
/// The start of the name of the variable a call's result is held in while an
/// element of it is read and written.
const CALL_RESULT: &str = "__mutsu_call_result_";
/// The calls standing for an [`OpCode::HeldCells`](crate::opcode::OpCode) of
/// their argument.
const HELD_BUF: &str = "__mutsu_held_buf_cells";
const HELD_SEQ: &str = "__mutsu_held_cells";
const HELD_ARRAY: &str = "__mutsu_held_array_cells";
const HELD_LIST: &str = "__mutsu_held_cell_list";
const KEPT_SLICE: &str = "__mutsu_kept_slice";
const HELD_ARRAY_LIST: &str = "__mutsu_held_array_cell_list";
const HELD_PAIRS: &str = "__mutsu_held_pairs";

/// The hyper method the subscript operator or argumentless method `op` becomes
/// when its results are written: `@a»[0]»++` steps the elements the subscripts
/// name, `$_ = 4 for @objects.reverse».size` writes the attributes.
// Cost: O(k), k = length of `op`.
fn hyper_cells(op: &str, args: &[Expr]) -> Option<String> {
    let subscript = matches!(op, "postcircumfix:<[ ]>" | "postcircumfix:<{ }>");
    let accessor =
        args.is_empty() && op.starts_with(|c: char| c.is_alphabetic()) && !op.contains(':');
    (subscript || accessor).then(|| format!("__mutsu_cells:{op}"))
}

/// Whether `expr` is `X[*]`.
// Cost: O(1).
fn is_whatever_slice(expr: &Expr) -> bool {
    matches!(expr, Expr::Index { index, is_positional: true, .. }
        if matches!(index.as_ref(), Expr::Whatever))
}

/// `iterable` rewritten to hand out containers, or `None` when it already does
/// or is no chain this module knows.
// Cost: O(n), n = AST nodes of `iterable`.
pub(super) fn containers_source(iterable: &Expr) -> Option<Expr> {
    // `@a[*]`: the slice hands out the containers when it is asked to.
    let slice = iterable.peel_parens();
    if is_whatever_slice(slice) {
        return Some(cells_of(slice, HeldCells::Buf));
    }
    link_source(
        iterable,
        Link {
            inner: false,
            kept: false,
            reordered: false,
        },
    )
}

/// Where the list a link of the chain answers goes.
#[derive(Clone, Copy)]
struct Link {
    /// To another method of the chain.
    inner: bool,
    /// To a variable or a list, which outlive the statement. A `Buf` there
    /// gives its values: the element references it would give are `Proxy`s,
    /// and the methods of a List read those as items (`$l.sum`).
    kept: bool,
    /// To a method that puts the items in another order.
    reordered: bool,
}

impl Link {
    /// The link before the method `method` of this one.
    // Cost: O(1).
    fn below(self, method: &str) -> Self {
        Self {
            inner: true,
            reordered: matches!(method, "sort" | "reverse"),
            ..self.cut_by(method)
        }
    }

    /// This link when `method` answers it: the Lists `.rotor` and its like cut
    /// are read whole like a stored one (`for $b.rotor(2) { .sum }`).
    // Cost: O(1).
    fn cut_by(self, method: &str) -> Self {
        Self {
            kept: self.kept
                || matches!(method, "rotor" | "batch" | "combinations" | "permutations"),
            ..self
        }
    }
}

/// [`containers_source`] of a chain, or of one link of it.
// Cost: O(n), n = AST nodes of `iterable`.
// ast-walkers: allow -- a rewrite along a method chain down to its array
fn link_source(iterable: &Expr, link: Link) -> Option<Expr> {
    match iterable {
        Expr::Grouped(list) => Some(Expr::Grouped(Box::new(link_source(list, link)?))),
        Expr::MethodCall {
            target,
            name,
            args,
            modifier: None,
            quoted: false,
            sugar,
        } => {
            let method = name.as_str();
            let args_fit = match method {
                "map" | "flatmap" | "duckmap" => {
                    matches!(args.as_slice(), [block] if denotes_block(block))
                }
                "sort" => sorts_items(args),
                // One rolled item is a value.
                "roll" => !args.is_empty(),
                // What `.pick` hands out itself are values, too.
                "pick" => link.reordered && !args.is_empty(),
                _ => true,
            };
            // `.flat` of a slice takes the lists in it apart: `@a[(1, 2), 3].flat`.
            if method == "flat" && is_slice(target.peel_parens()) {
                return Some(Expr::MethodCall {
                    target: Box::new(call_helper(KEPT_SLICE, target.peel_parens().clone())),
                    name: *name,
                    args: args.clone(),
                    modifier: None,
                    quoted: false,
                    sugar: *sugar,
                });
            }
            // `(|@a).flat`: that of the slipped elements' containers.
            if method == "flat" && slip_operand(target.peel_parens()).is_some() {
                check_root(target)?;
                return Some(Expr::MethodCall {
                    target: Box::new(link_source(target, link.below(method))?),
                    name: *name,
                    args: args.clone(),
                    modifier: None,
                    quoted: false,
                    sugar: *sugar,
                });
            }
            if !args_fit || !(takes_values(method) || keeps_containers(method)) {
                return None;
            }
            check_root(target)?;
            // `$q = @a[0, 1].reverse`: the slice as a List of the containers.
            if link.kept && is_slice(target.peel_parens()) {
                let args = match args.as_slice() {
                    [block] if matches!(method, "map" | "flatmap" | "duckmap") => {
                        vec![container_block(block)?]
                    }
                    _ => args.clone(),
                };
                return Some(Expr::MethodCall {
                    target: Box::new(call_helper(KEPT_SLICE, target.peel_parens().clone())),
                    name: *name,
                    args,
                    modifier: None,
                    quoted: false,
                    sugar: *sugar,
                });
            }
            if let Some(held) = held_list(target) {
                // `$x.list.map(...)`: the inner `.list` is rewritten, not its
                // variable.
                let below = if std::ptr::eq(held, target.peel_parens()) {
                    None
                } else {
                    Some(link_source(target, link.below(method))?)
                };
                return held_source(iterable, below, method, args, link);
            }
            // An Array's `.List` holds the values, and its `.list`, `.eager`
            // and `.cache` are the Array itself, not a list of its elements.
            if matches!(method, "List" | "list" | "eager" | "cache") && is_array_itself(target) {
                return None;
            }
            let new_target = if is_array_itself(target) {
                // The other rows already read the containers of a variable.
                // These do so only for a caller that asks for them, which the
                // next method of a chain does not.
                (takes_values(method) || matches!(method, "reverse" | "sort")).then(|| {
                    // A Seq is not rotated in place of its Array: a List is.
                    let helper = if method == "rotate" { CELL_LIST } else { CELLS };
                    call_helper(helper, array_behind(target).clone())
                })
            } else {
                link_source(target, link.below(method))
            };
            // A `.map` block that computes its value hands out no container,
            // whatever it was given.
            let new_args = match (method, args.as_slice()) {
                ("map" | "flatmap" | "duckmap", [block]) => {
                    Some(vec![container_block_of(target, block)?])
                }
                _ => None,
            };
            if new_target.is_none() && new_args.is_none() {
                return None;
            }
            let call = Expr::MethodCall {
                target: new_target.map_or_else(|| target.clone(), Box::new),
                name: *name,
                args: new_args.unwrap_or_else(|| args.clone()),
                modifier: None,
                quoted: false,
                sugar: *sugar,
            };
            // The next method of the chain takes the values of a rotated List,
            // and the containers of the `.values` of one.
            Some(if link.inner && method == "rotate" {
                cells_of(&call, HeldCells::ListedList)
            } else {
                call
            })
        }
        // `(|@a).reverse`, `(|$x).List`: a list of the elements' containers.
        Expr::Unary {
            op: op @ TokenKind::Pipe,
            expr,
            word,
        } if link.inner => {
            let operand = expr.peel_parens();
            let cells = if is_array_itself(operand) {
                cells_of(array_behind(operand), HeldCells::ListedList)
            } else if matches!(operand, Expr::Var(_) | Expr::Index { .. }) && !is_slice(operand) {
                cells_of(operand, HeldCells::ArrayList)
            } else {
                link_source(operand, link)?
            };
            Some(Expr::Unary {
                op: op.clone(),
                expr: Box::new(cells),
                word: *word,
            })
        }
        Expr::HyperMethodCall {
            target,
            name,
            args,
            modifier: None,
            quoted: false,
        } => Some(Expr::HyperMethodCall {
            target: target.clone(),
            name: Symbol::intern(&hyper_cells(name.as_str(), args)?),
            args: args.clone(),
            modifier: None,
            quoted: false,
        }),
        // One of the Lists `.rotor` and `.batch` cut: `@a.rotor(2)[0][1] = 9`.
        Expr::Index {
            target,
            index,
            is_positional: true,
            spelling,
        } if cuts_lists(target) => Some(Expr::Index {
            target: Box::new(link_source(
                target,
                Link {
                    inner: false,
                    ..link
                },
            )?),
            index: index.clone(),
            is_positional: true,
            spelling: *spelling,
        }),
        // `values(@a)[0] = 3` is `@a.values[0] = 3`, and `list(@a)` is `@a`.
        Expr::Call { name, args, .. }
            if let [list @ (Expr::ArrayVar(_) | Expr::HashVar(_))] = args.as_slice()
                && matches!(name.as_str(), "values" | "pairs" | "kv" | "list") =>
        {
            if name.as_str() == "list" {
                return matches!(list, Expr::ArrayVar(_)).then(|| list.clone());
            }
            let call = Expr::MethodCall {
                target: Box::new(list.clone()),
                name: *name,
                args: Vec::new(),
                modifier: None,
                quoted: false,
                sugar: false,
            };
            Some(link_source(&call, link).unwrap_or(call))
        }
        // `$_++ for list($x, $y)`
        Expr::Call { .. } if let Some(items) = listed_items(iterable) => Some(items),
        // A user's routine of the same name is an `Expr::UserRoutineCall`
        // (`own_list_routines.rs`).
        Expr::Call { name, args, listop } => {
            let args = match (name.as_str(), args.as_slice()) {
                ("reverse" | "sort" | "unique" | "squish" | "repeated", [list]) => {
                    vec![containers_arg(list)?]
                }
                ("unique" | "squish" | "repeated", [list, named @ ..])
                    if named.iter().all(super::Compiler::is_named_arg_expr) =>
                {
                    let mut args = vec![containers_arg(list)?];
                    args.extend_from_slice(named);
                    args
                }
                ("sort", [by, list]) if sorts_items(std::slice::from_ref(by)) => {
                    vec![by.clone(), containers_arg(list)?]
                }
                ("flat", [list]) if is_slice(list) => {
                    vec![call_helper(KEPT_SLICE, list.clone())]
                }
                // `for slip(@a) { $_++ }`, `for slip(|@a), 3 { $_++ }`.
                ("slip", [list]) => {
                    let list = slip_operand(list).unwrap_or(list);
                    let cells = if is_array_itself(list) {
                        array_behind(list).clone()
                    } else {
                        link_source(list, link.below("slip"))?
                    };
                    vec![cells_of(&cells, HeldCells::ListedList)]
                }
                ("map", [block, list]) if denotes_block(block) => {
                    check_root(list)?;
                    let new_list = containers_arg(list);
                    vec![
                        container_block(block)?,
                        new_list.unwrap_or_else(|| list.clone()),
                    ]
                }
                _ => return None,
            };
            Some(Expr::Call {
                name: *name,
                args,
                listop: *listop,
            })
        }
        // `for (do for @a { $_ }) { ... }`: the inner loop's values.
        Expr::DoStmt(stmt) => {
            let Stmt::For {
                iterable: inner,
                param_def,
                params_def,
                body,
                rw_block,
                ..
            } = stmt.as_ref()
            else {
                return None;
            };
            check_root(inner)?;
            let defs: Vec<&ParamDef> = param_def.iter().chain(params_def.iter()).collect();
            let body = container_body(body, &defs, *rw_block)?;
            let mut stmt = stmt.clone();
            if let Stmt::For {
                iterable: inner,
                body: old,
                ..
            } = stmt.as_mut()
            {
                *old = body;
                if let Some(cells) = containers_source(inner) {
                    *inner = cells;
                }
            }
            Some(Expr::DoStmt(stmt))
        }
        // `for do { @a[0, 1] } { ... }`
        Expr::DoBlock {
            origin: crate::ast::DoBlockOrigin::SourceBlock,
            ..
        } => answering_kept_slices(iterable),
        _ => None,
    }
}

/// The List `($x, $y)` that the call `list($x, $y)` answers. One argument is
/// taken apart instead, and is not answered here.
// Cost: O(n), n = AST nodes of `call`.
pub(super) fn listed_items(call: &Expr) -> Option<Expr> {
    let Expr::Call { name, args, .. } = call else {
        return None;
    };
    let is_list = *name == crate::sym!("list") && args.len() > 1;
    (is_list
        && !args
            .iter()
            .any(|arg| slip_operand(arg).is_none() && super::Compiler::is_named_arg_expr(arg)))
    .then(|| Expr::ArrayLiteral(args.clone()))
}

/// [`link_source`] of the method call `call` on a value that may turn out to be
/// an Array or a `Buf`: `$x.map({ $_ })`, `%h<a>.reverse`. `below` is the
/// rewritten invocant when it is a call itself.
// Cost: O(n), n = AST nodes of `call`.
fn held_source(
    call: &Expr,
    below: Option<Expr>,
    method: &str,
    args: &[Expr],
    link: Link,
) -> Option<Expr> {
    let Expr::MethodCall { target, .. } = call else {
        return None;
    };
    let link = link.cut_by(method);
    let answers_itself = matches!(method, "list" | "eager" | "cache");
    let cells = match method {
        "rotate" if link.kept => HeldCells::ArrayList,
        "rotate" => HeldCells::List,
        // `Buf.reverse` is another Buf.
        "reverse" => HeldCells::ArraySeq,
        // Behind another method the Array's own `.list` is read for its
        // elements; the others hand out the containers of an Array already.
        _ if takes_values(method)
            || matches!(method, "sort" | "Seq")
            || (link.inner && answers_itself) =>
        {
            if link.kept {
                HeldCells::ArraySeq
            } else {
                HeldCells::Seq
            }
        }
        _ if link.kept => return None,
        _ => HeldCells::Buf,
    };
    let held = below.unwrap_or_else(|| {
        let held = target.peel_parens();
        // `(1 ?? @a[0, 1] !! 0).reverse`: a slice it answers is a list.
        let kept = answering_kept_slices(held);
        let held = kept.as_ref().unwrap_or(held);
        match cells_of(held, cells) {
            Expr::Call {
                name,
                mut args,
                listop,
            } if is_variable_list(call) => {
                args.push(Expr::Literal(crate::ast::Literal::TRUE));
                Expr::Call { name, args, listop }
            }
            cells => cells,
        }
    });
    let mut call = call.clone();
    if let Expr::MethodCall {
        target,
        args: new_args,
        ..
    } = &mut call
    {
        **target = held;
        if let ("map" | "flatmap" | "duckmap", [block]) = (method, args) {
            // A block that computes its value hands out no container.
            *new_args = vec![either_block(block, container_block(block)?)];
        }
    }
    Some(if link.inner && method == "rotate" {
        cells_of(&call, HeldCells::ListedList)
    } else {
        call
    })
}

/// `held` read for its element containers.
// Cost: O(n), n = AST nodes of `held`.
fn cells_of(held: &Expr, cells: HeldCells) -> Expr {
    let name = match cells {
        HeldCells::Buf => HELD_BUF,
        HeldCells::Seq => HELD_SEQ,
        HeldCells::ArraySeq => HELD_ARRAY,
        HeldCells::List => HELD_LIST,
        HeldCells::ArrayList => HELD_ARRAY_LIST,
        HeldCells::Pairs => HELD_PAIRS,
        HeldCells::ListedSeq => CELLS,
        HeldCells::ListedList => CELL_LIST,
    };
    call_helper(name, held.clone())
}

/// `list`, the invocant or the operand of `method`, read as the Pairs that
/// share the values' containers when it is a Hash at run time: `%h.sort` for
/// `.value++ for %h.sort`. `None` when `method` hands out no item of its list,
/// or `list` is no variable or element.
// Cost: O(1), plus a copy of `list`.
pub(super) fn pairs_source(list: &Expr, method: &str) -> Option<Expr> {
    let hands_out_items = matches!(
        method,
        "sort"
            | "reverse"
            | "first"
            | "head"
            | "tail"
            | "skip"
            | "min"
            | "max"
            | "rotate"
            | "rotor"
            | "batch"
            | "pick"
            | "roll"
            | "unique"
            | "squish"
            | "map"
            | "flatmap"
            | "List"
            | "Seq"
            | "Slip"
            | "flat"
            | "Array"
            | "classify"
            | "categorize"
    );
    let list = list.peel_parens();
    // `(|%h).map`, `(|%h, |%j).map`: the hashes slipped into a list.
    if hands_out_items && let Some(pairs) = slipped_pairs(list) {
        return Some(pairs);
    }
    if hands_out_items
        && let Expr::ArrayLiteral(items) = list
        && items.iter().any(|item| slipped_pairs(item).is_some())
    {
        let items = items
            .iter()
            .map(|item| match slipped_pairs(item) {
                Some(pairs) => Expr::Unary {
                    op: TokenKind::Pipe,
                    expr: Box::new(pairs),
                    word: false,
                },
                None => item.clone(),
            })
            .collect();
        return Some(Expr::ArrayLiteral(items));
    }
    // What `containers_source` made of `$h`, which leaves a Hash as it is.
    let held = match held_cells_call(list) {
        Some((held, HeldCells::Seq | HeldCells::ArraySeq | HeldCells::Buf)) => held.peel_parens(),
        _ => list,
    };
    let is_variable =
        |expr: &Expr| matches!(expr, Expr::HashVar(_) | Expr::Var(_) | Expr::Index { .. });
    // `%$g` and `%($g)`.
    let names_hash = match held {
        Expr::MethodCall {
            target,
            name,
            args,
            sugar: true,
            ..
        } => name.as_str() == "hash" && args.is_empty() && is_variable(target.peel_parens()),
        Expr::Contextualizer {
            kind: ContextKind::Hash,
            inner,
        } => is_variable(inner.peel_parens()),
        _ => is_variable(held),
    };
    (hands_out_items && names_hash).then(|| cells_of(list, HeldCells::Pairs))
}

/// Whether `list` is spelled as a hash: `%h`, `%$h` or `%($h)`.
// Cost: O(1).
fn names_a_hash(list: &Expr) -> bool {
    match list.peel_parens() {
        Expr::HashVar(_)
        | Expr::Contextualizer {
            kind: ContextKind::Hash,
            ..
        } => true,
        Expr::MethodCall {
            name,
            args,
            sugar: true,
            ..
        } => name.as_str() == "hash" && args.is_empty(),
        _ => false,
    }
}

impl super::Compiler {
    /// [`stored_containers`], and for `my @p = %h` in a unit that writes some
    /// `.value` the Pairs that share the values' containers.
    // Cost: that of `core_list_cells`.
    pub(super) fn stored_source(&self, name: &str, bind: bool, value: &Expr) -> Option<Expr> {
        self.core_list_cells(value, |list| stored_containers(name, bind, list))
            .or_else(|| {
                (!bind
                    && self.unit_writes.pair_values
                    && name.starts_with('@')
                    && names_a_hash(value))
                .then(|| pairs_source(value, "Array"))
                .flatten()
            })
            // `my @b := (@a[0, 1])`, `my @b := $c ?? @a[0, 1] !! 3`: a slice
            // that is the source itself is bound with its containers.
            .or_else(|| {
                (bind && name.starts_with('@'))
                    .then(|| answering_kept_slices(value))
                    .flatten()
            })
    }
}

/// The loop source `|%h` as the Pairs that share the values' containers:
/// `for |%h { .value = 9 }`.
// Cost: O(1), plus a copy of the operand.
pub(super) fn slipped_pairs(source: &Expr) -> Option<Expr> {
    let operand = slip_operand(source.peel_parens())?;
    matches!(operand.peel_parens(), Expr::HashVar(_)).then(|| cells_of(operand, HeldCells::Pairs))
}

/// Whether `target` is a chain of method calls [`chained_items`] made read the
/// containers of its source.
// Cost: O(d), d = links of the chain.
pub(super) fn reads_held_cells(target: &Expr) -> bool {
    let mut link = target.peel_parens();
    while let Expr::MethodCall { target, .. } = link {
        link = target.peel_parens();
        if matches!(held_cells_call(link), Some((_, cells)) if cells != HeldCells::Pairs) {
            return true;
        }
    }
    false
}

/// `target`, or the variable or element [`pairs_source`] made it of.
// Cost: O(1).
pub(super) fn behind_pairs(target: &Expr) -> &Expr {
    match held_cells_call(target) {
        Some((held, HeldCells::Pairs)) => held_cells_call(held).map_or(held, |(held, _)| held),
        _ => target,
    }
}

/// The `[ ]` or `{ }` subscript `expr`, when it picks a list of elements.
// Cost: O(d), d = dimensions of the subscript.
pub(super) fn is_slice(expr: &Expr) -> bool {
    if let Expr::MultiDimIndex { dimensions, .. } = expr {
        return dimensions
            .iter()
            .any(super::Compiler::multidim_dim_is_slice_syntax);
    }
    let Expr::Index {
        target,
        index,
        is_positional,
        ..
    } = expr
    else {
        return false;
    };
    match crate::ast::subscript_adverb::subscript_what(target, index) {
        "slice" => *is_positional,
        "element access" => *is_positional && index_makes_a_list(index),
        what => matches!(what, "whatever slice" | "{} slice"),
    }
}

/// Whether the subscript `index`, written as neither a list nor a range, makes
/// one: `1, 3 ... 7`, `*-2 .. *`, `(1, 2).Seq`, `@a.grep(...)`, `|$i`, `{ 1, 2 }`.
/// The run time looks at what it made, so a wrong guess costs that look only;
/// an index that may be the number of one element is left out.
// Cost: O(1), plus the parentheses around `index`.
fn index_makes_a_list(index: &Expr) -> bool {
    let index = index.peel_parens();
    match index {
        Expr::MethodCall { name, .. } => matches!(
            name.as_str(),
            "list"
                | "List"
                | "Seq"
                | "Slip"
                | "lazy"
                | "eager"
                | "cache"
                | "flat"
                | "grep"
                | "map"
                | "keys"
                | "values"
                | "reverse"
                | "rotate"
                | "sort"
                | "unique"
        ),
        Expr::Contextualizer {
            kind: ContextKind::List,
            ..
        } => true,
        Expr::Unary { op, .. } => matches!(op, TokenKind::Pipe),
        Expr::AnonSub { body, .. } => matches!(
            crate::ast::last_value_stmt(body, crate::ast::TailSkip::Markers),
            Some(Stmt::Expr(Expr::ArrayLiteral(_)))
        ),
        Expr::WhateverCurry(..) | Expr::Binary { .. } => super::Compiler::for_index_is_slice(index),
        _ => false,
    }
}

/// `expr` with the slices it may answer read as Lists of the elements'
/// containers: `(@a[0, 1])`, `$c ?? @a[0, 1] !! 0`, `do if $c { @a[0, 1] }`.
/// `None` when it answers none, or is itself a slice.
// Cost: O(n), n = AST nodes of `expr`.
// ast-walkers: allow -- a rewrite of the places whose value is that of `expr`
pub(super) fn answering_kept_slices(expr: &Expr) -> Option<Expr> {
    let answer = |expr: &Expr| {
        if is_slice(expr) {
            Some(call_helper(KEPT_SLICE, expr.clone()))
        } else {
            answering_kept_slices(expr)
        }
    };
    let either = |first: &Expr, second: &Expr| {
        let (new_first, new_second) = (answer(first), answer(second));
        (new_first.is_some() || new_second.is_some()).then(|| {
            (
                Box::new(new_first.unwrap_or_else(|| first.clone())),
                Box::new(new_second.unwrap_or_else(|| second.clone())),
            )
        })
    };
    match expr {
        Expr::Grouped(inner) => Some(Expr::Grouped(Box::new(answer(inner)?))),
        Expr::Ternary {
            cond,
            then_expr,
            else_expr,
        } => {
            let (then_expr, else_expr) = either(then_expr, else_expr)?;
            Some(Expr::Ternary {
                cond: cond.clone(),
                then_expr,
                else_expr,
            })
        }
        Expr::DoBlock {
            body,
            label,
            origin,
        } => Some(Expr::DoBlock {
            body: body_answering_kept_slices(body)?,
            label: label.clone(),
            origin: *origin,
        }),
        Expr::Try { body, catch } => Some(Expr::Try {
            body: body_answering_kept_slices(body)?,
            catch: catch.clone(),
        }),
        Expr::DoStmt(stmt) => {
            let mut stmt = stmt.clone();
            match stmt.as_mut() {
                Stmt::If {
                    then_branch,
                    else_branch,
                    ..
                } => {
                    let then_kept = body_answering_kept_slices(then_branch);
                    let else_kept = body_answering_kept_slices(else_branch);
                    if then_kept.is_none() && else_kept.is_none() {
                        return None;
                    }
                    if let Some(body) = then_kept {
                        *then_branch = body;
                    }
                    if let Some(body) = else_kept {
                        *else_branch = body;
                    }
                }
                Stmt::Given { body, .. } => *body = body_answering_kept_slices(body)?,
                Stmt::Expr(value) => *value = answer(value)?,
                _ => return None,
            }
            Some(Expr::DoStmt(stmt))
        }
        _ => None,
    }
}

/// `body` with [`answering_kept_slices`] applied to its last statement.
// Cost: O(n), n = AST nodes of `body`.
// ast-walkers: allow -- the last statement of a body
fn body_answering_kept_slices(body: &[Stmt]) -> Option<Vec<Stmt>> {
    let (Stmt::Expr(last), rest) = body.split_last()? else {
        return None;
    };
    let last = if is_slice(last) {
        call_helper(KEPT_SLICE, last.clone())
    } else {
        answering_kept_slices(last)?
    };
    let mut body = rest.to_vec();
    body.push(Stmt::Expr(last));
    Some(body)
}

/// The value `expr` stored as one item of a container (`%h<k> = @a[0, 1]`,
/// `@c.push(@a[0, 1])`), with the slices it answers kept as Lists of the
/// elements' containers. `None` when it answers none.
// Cost: O(n), n = AST nodes of the places `expr` answers.
pub(super) fn stored_item(expr: &Expr) -> Option<Expr> {
    if is_slice(expr) {
        return Some(call_helper(KEPT_SLICE, expr.clone()));
    }
    let slip = matches!(expr.peel_parens(), Expr::MethodCall { name, args, .. }
        if args.is_empty() && name.as_str() == "Slip");
    slip.then(|| kept_source(expr))
        .flatten()
        .or_else(|| answering_kept_slices(expr))
}

/// `items` with [`stored_item`] applied to each. `None` when it changes none.
// Cost: O(n), n = AST nodes of the places the items answer.
pub(super) fn stored_items(items: &[Expr]) -> Option<Vec<Expr>> {
    let mut stored: Option<Vec<Expr>> = None;
    for (i, item) in items.iter().enumerate() {
        if let Some(kept) = stored_item(item) {
            stored.get_or_insert_with(|| items.to_vec())[i] = kept;
        }
    }
    stored
}

/// Whether `expr` is a slice with a list among its indices, whose own lists are
/// items: `@a[(0, 1), 2]`.
// Cost: O(k), k = indices.
pub(super) fn is_nested_slice(expr: &Expr) -> bool {
    matches!(expr, Expr::Index { index, is_positional: true, .. }
        if matches!(index.peel_parens(), Expr::ArrayLiteral(items)
            if items.iter().any(|item| super::Compiler::for_index_is_slice(item.peel_parens()))))
}

/// [`answering_kept_slices`], also of an `expr` that is itself a slice.
// Cost: O(n), n = AST nodes of `expr`.
pub(super) fn keeping_slices(expr: &Expr) -> Option<Expr> {
    if is_slice(expr) {
        return Some(call_helper(KEPT_SLICE, expr.clone()));
    }
    answering_kept_slices(expr)
}

/// The slice of a call [`answering_kept_slices`] built.
// Cost: O(1).
pub(super) fn kept_slice(expr: &Expr) -> Option<&Expr> {
    match expr {
        Expr::Call { name, args, .. } if name.as_str() == KEPT_SLICE => args.first(),
        _ => None,
    }
}

/// The value `held_cells_call` is compiled for, when `expr` is one of the calls
/// [`cells_of`] builds.
// Cost: O(1).
pub(super) fn held_cells_call(expr: &Expr) -> Option<(&Expr, HeldCells)> {
    let Expr::Call { name, args, .. } = expr else {
        return None;
    };
    let cells = match name.as_str() {
        HELD_BUF => HeldCells::Buf,
        HELD_SEQ => HeldCells::Seq,
        HELD_ARRAY => HeldCells::ArraySeq,
        HELD_LIST => HeldCells::List,
        HELD_ARRAY_LIST => HeldCells::ArrayList,
        HELD_PAIRS => HeldCells::Pairs,
        _ => return None,
    };
    args.first().map(|held| (held, cells))
}

/// Whether `call` is `$x.list`, which lists the container `$x` when that holds
/// one plain value. `@$x` and `@($x)` list its value.
// Cost: O(1).
fn is_variable_list(call: &Expr) -> bool {
    matches!(
        call,
        Expr::MethodCall {
            target,
            name,
            args,
            modifier: None,
            quoted: false,
            sugar: false,
        } if *name == crate::sym!("list")
            && args.is_empty()
            && matches!(target.peel_parens(), Expr::Var(_))
    )
}

/// The variable of [`is_variable_list`], when `expr` is a call [`held_source`]
/// built for one.
// Cost: O(1).
pub(super) fn held_variable_list(expr: &Expr) -> Option<&str> {
    let Expr::Call { args, .. } = expr else {
        return None;
    };
    match args.as_slice() {
        [Expr::Var(name), _] => Some(name),
        _ => None,
    }
}

/// The list `expr` reads the element containers of, when it is one of the calls
/// [`cells_of`] builds for a list that is no scalar's.
// Cost: O(1).
pub(super) fn listed_cells_call(expr: &Expr) -> Option<(&Expr, HeldCells)> {
    let Expr::Call { name, args, .. } = expr else {
        return None;
    };
    let cells = match name.as_str() {
        CELLS => HeldCells::ListedSeq,
        CELL_LIST => HeldCells::ListedList,
        _ => return None,
    };
    args.first().map(|list| (list, cells))
}

/// The scalar variable `target` reads the element containers of, when it is one
/// of the calls [`cells_of`] builds.
// Cost: O(1).
pub(super) fn held_scalar(target: &Expr) -> Option<&Expr> {
    held_cells_call(target)
        .map(|(held, _)| held)
        .filter(|held| matches!(held, Expr::Var(_)))
}

/// The value at the bottom of `target` when it is no `@` or `%` variable but
/// may hold a list: a scalar, an element, an accessor's answer. Methods that
/// answer their invocant are looked through.
// Cost: O(n), n = methods of the chain.
fn held_list(target: &Expr) -> Option<&Expr> {
    let held = array_behind(target);
    let accessor = matches!(
        held,
        Expr::MethodCall { name, args, modifier: None, quoted: false, .. }
            if args.is_empty() && !keeps_containers(name.as_str()) && !takes_values(name.as_str())
    ) && !flattens_slice(held);
    let listed = match held {
        Expr::Contextualizer {
            kind: ContextKind::List,
            inner,
        }
        | Expr::ZenSlice(inner) => !matches!(inner.peel_parens(), Expr::ArrayVar(_)),
        _ => false,
    };
    (accessor
        || listed
        || chooses(held)
        || is_routine_call(held)
        || matches!(held, Expr::Var(_) | Expr::Index { .. }))
    .then_some(held)
}

/// Whether `expr` is `@a[0, 1].flat` or `flat(@a[0, 1])`, whose items [`link_source`] makes the
/// elements' containers.
// Cost: O(d), d = dimensions of the subscript.
fn flattens_slice(expr: &Expr) -> bool {
    matches!(expr, Expr::MethodCall { target, name, args, modifier: None, quoted: false, .. }
        if args.is_empty() && *name == crate::sym!("flat") && is_slice(target.peel_parens()))
        || matches!(expr, Expr::Call { name, args, .. } if *name == crate::sym!("flat")
            && matches!(args.as_slice(), [list] if is_slice(list)))
}

/// Whether `expr` calls a routine whose answer may be an Array of the program,
/// and not one of the list routines [`link_source`] knows.
// Cost: O(1).
fn is_routine_call(expr: &Expr) -> bool {
    match expr {
        Expr::UserRoutineCall { .. } | Expr::CallOn { .. } => true,
        Expr::Call { name, .. } => {
            let name = name.as_str();
            !(name.starts_with("__mutsu")
                || matches!(
                    name,
                    "values"
                        | "pairs"
                        | "kv"
                        | "keys"
                        | "list"
                        | "reverse"
                        | "sort"
                        | "unique"
                        | "squish"
                        | "repeated"
                        | "flat"
                        | "slip"
                        | "map"
                        | "grep"
                        | "first"
                ))
        }
        _ => false,
    }
}

/// Whether `expr` answers one of the operands or statements in it, which may be
/// an Array: `$c ?? @a !! @b`, `@a // 0`, `(@a if $c)`, `do { @a }`.
// Cost: O(1).
fn chooses(expr: &Expr) -> bool {
    match expr {
        Expr::Ternary { .. } => true,
        Expr::Binary { op, .. } => matches!(
            op,
            TokenKind::OrOr
                | TokenKind::SlashSlash
                | TokenKind::AndAnd
                | TokenKind::OrWord
                | TokenKind::AndWord
                | TokenKind::AndThen
        ),
        Expr::DoStmt(stmt) => matches!(stmt.as_ref(), Stmt::If { .. } | Stmt::Given { .. }),
        Expr::DoBlock {
            origin: crate::ast::DoBlockOrigin::SourceBlock,
            ..
        } => true,
        _ => false,
    }
}

/// [`containers_source`] where the program only keeps the list (`$r = LIST`,
/// `(LIST, 1)`). What a scalar holds is looked at for the methods that list
/// its elements; an element or an accessor's answer is left alone, so that
/// reading one costs what it did.
// Cost: O(n), n = AST nodes of `iterable`.
pub(super) fn kept_source(iterable: &Expr) -> Option<Expr> {
    let mut link = iterable.peel_parens();
    let lists = |method: &str| {
        takes_values(method)
            || matches!(
                method,
                "list" | "List" | "Seq" | "values" | "reverse" | "sort"
            )
    };
    while let Expr::MethodCall { target, name, .. } = link {
        let method = name.as_str();
        if is_slice(target.peel_parens())
            && (lists(method)
                || matches!(
                    method,
                    "cache" | "eager" | "flat" | "head" | "tail" | "skip"
                ))
        {
            break;
        }
        if let Some(held) = held_list(target) {
            // `$s = $o.items.Slip` is written for the elements themselves.
            let known = matches!(held, Expr::Var(_)) || chooses(held);
            if !(known && lists(method) || method == "Slip") {
                return None;
            }
            break;
        }
        link = target.peel_parens();
    }
    link_source(
        iterable,
        Link {
            inner: false,
            kept: true,
            reordered: false,
        },
    )
}

/// The list `value` stored in the variable `name`, handing out containers:
/// `$r = @a.map({ $_ })` keeps the elements' containers where an `@` or `%`
/// variable copies the values. A binding keeps them whatever the sigil.
// Cost: O(n), n = AST nodes of `value`.
fn stored_containers(name: &str, bind: bool, value: &Expr) -> Option<Expr> {
    // An array copies the items, but the Lists `.rotor` cut stay the same
    // Lists of the elements' containers.
    if !bind
        && name.starts_with(['@', '%', '&'])
        && !(name.starts_with('@') && answers_cut_lists(value))
    {
        return None;
    }
    if bind {
        link_source(
            value,
            Link {
                inner: false,
                kept: true,
                reordered: false,
            },
        )
        .or_else(|| {
            // `@a.sort(-*)[0] += 5` holds the list in a temporary: the write
            // goes to a copy there, too.
            name.starts_with(CALL_RESULT)
                .then(|| sorted_copies(value))
                .flatten()
        })
    } else {
        kept_source(value)
    }
}

/// Whether `method` answers one item of its invocant, as it is.
// Cost: O(1).
fn picks_item(method: &str) -> bool {
    matches!(method, "head" | "tail" | "first")
}

/// The invocant of the assignment `invocant.method = value`, handing out
/// containers when `method` answers one of its items: `@a.skip(1).head = 9`.
// Cost: O(n), n = AST nodes of `invocant`.
pub(super) fn picked_from(invocant: &Expr, method: &Expr) -> Option<Expr> {
    let Expr::Literal(method) = method else {
        return None;
    };
    method
        .as_str()
        .filter(|method| picks_item(method))
        .and_then(|_| pick_source(invocant))
}

/// The list `.head`, `.tail` or `.first` picks a container from: a slice hands
/// out those of its elements (`@a[1..2].head = 7`).
// Cost: O(n), n = AST nodes of `list`.
fn pick_source(list: &Expr) -> Option<Expr> {
    let slice = list.peel_parens();
    if is_slice(slice) && !is_whatever_slice(slice) {
        return Some(call_helper(KEPT_SLICE, slice.clone()));
    }
    containers_source(list)
}

/// The initializer of a `my %m is Map`, handing out the containers of its
/// items. `None` for a list that holds them already.
// Cost: O(n), n = AST nodes of `init`.
pub(super) fn map_entries_source(init: &Expr) -> Option<Expr> {
    pick_source(init)
}

/// The subscript or the pick (`LIST.head`) `element` with its target rewritten
/// by [`containers_source`].
// Cost: O(n), n = AST nodes of `element`.
pub(super) fn element_of_containers(element: &Expr) -> Option<Expr> {
    if let Expr::MethodCall {
        target,
        name,
        args,
        modifier: None,
        quoted: false,
        sugar,
    } = element
        && picks_item(name.as_str())
    {
        return Some(Expr::MethodCall {
            target: Box::new(pick_source(target)?),
            name: *name,
            args: args.clone(),
            modifier: None,
            quoted: false,
            sugar: *sugar,
        });
    }
    let Expr::Index {
        target,
        index,
        is_positional: true,
        spelling,
    } = element
    else {
        return None;
    };
    Some(Expr::Index {
        target: Box::new(containers_source(target).or_else(|| sorted_copies(target))?),
        index: index.clone(),
        is_positional: true,
        spelling: *spelling,
    })
}

/// The argument `arg` of a routine that may write the items it gets, handing
/// out containers: `f(@a.unique)`, `f(p => @a.rotate)`, `f(@a.values[0])`.
/// `.reverse` and `.sort` of an Array hand them out by themselves. A `.map`
/// whose block does more than answer a variable is left alone: mostly it
/// computes a value or picks one out of an item, for a routine that reads it.
// ast-walkers: allow -- it follows the value of one pair, not a subtree
// Cost: O(n), n = AST nodes of `arg`.
pub(super) fn argument_source(arg: &Expr) -> Option<Expr> {
    if let Expr::Binary {
        left,
        op: TokenKind::FatArrow,
        right,
        form,
    } = arg
    {
        return Some(Expr::Binary {
            left: left.clone(),
            op: TokenKind::FatArrow,
            right: Box::new(argument_source(right)?),
            form: *form,
        });
    }
    element_of_containers(arg).or_else(|| match arg.peel_parens() {
        list @ (Expr::MethodCall { .. } | Expr::Call { .. }) if !maps_items(list) => {
            kept_source(arg)
        }
        _ => None,
    })
}

/// Whether a method of the chain `list`, or the routine it calls, answers what
/// a block computes from the items, or puts them in an order of its own.
// Cost: O(d), d = length of the chain.
fn maps_items(list: &Expr) -> bool {
    let answers_others = |name: Symbol, args: &[Expr]| match name.as_str() {
        "sort" => true,
        "map" | "flatmap" | "duckmap" => !args.iter().any(answers_variable),
        _ => false,
    };
    let mut link = list.peel_parens();
    loop {
        match link {
            Expr::MethodCall {
                target, name, args, ..
            } => {
                if answers_others(*name, args) {
                    return true;
                }
                link = target.peel_parens();
            }
            Expr::Call { name, args, .. } => return answers_others(*name, args),
            _ => return false,
        }
    }
}

/// `{ $_ }`, `-> $x is rw { $x }`: a block whose only statement is a variable.
// Cost: O(s), s = statements of the block.
fn answers_variable(block: &Expr) -> bool {
    let (Expr::AnonSub { body, .. } | Expr::AnonSubParams { body, .. }) = block.peel_parens()
    else {
        return false;
    };
    let mut statements = body
        .iter()
        .filter(|statement| !matches!(statement, Stmt::SetLine(..)));
    matches!(
        (statements.next(), statements.next()),
        (Some(Stmt::Expr(Expr::Var(_))), None)
    )
}

/// `Some` when every call of the chain `expr` keeps the items it gets, and its
/// bottom holds containers: an Array, a hash, whose Pairs carry them, or a list
/// literal, which holds those of its variables.
// Cost: O(d), d = length of the chain.
// ast-walkers: allow -- a spine: follows a method chain down to its array
fn check_root(expr: &Expr) -> Option<()> {
    match expr {
        Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::ArrayLiteral(_) => Some(()),
        Expr::Grouped(inner) => check_root(inner),
        _ if flattens_slice(expr) => Some(()),
        Expr::MethodCall {
            target,
            name,
            args,
            modifier: None,
            quoted: false,
            ..
        } if (keeps_containers(name.as_str()) || takes_values(name.as_str()))
            && (name.as_str() != "sort" || sorts_items(args)) =>
        {
            check_root(target)
        }
        Expr::Call { name, args, .. } if *name == crate::sym!("slip") => match args.as_slice() {
            [list] => check_root(slip_operand(list).unwrap_or(list)),
            _ => None,
        },
        Expr::Unary {
            op: TokenKind::Pipe,
            expr: operand,
            ..
        } => check_root(operand),
        Expr::DoBlock {
            origin: crate::ast::DoBlockOrigin::SourceBlock,
            ..
        } => Some(()),
        _ => held_list(expr).map(|_| ()),
    }
}

/// The methods whose row over an Array takes the elements' values.
// Cost: O(1).
fn takes_values(method: &str) -> bool {
    matches!(
        method,
        "map"
            | "flatmap"
            | "duckmap"
            | "unique"
            | "repeated"
            | "squish"
            | "rotate"
            | "Slip"
            | "lazy"
            | "toggle"
            | "rotor"
            | "batch"
            | "combinations"
            | "permutations"
            | "roll"
            | "pick"
    )
}

/// Whether the items of the chain `expr` are Lists that `.rotor`, `.batch`,
/// `.combinations` or `.permutations` made of the items of an array.
// Cost: O(d), d = length of the chain.
pub(super) fn cuts_lists(expr: &Expr) -> bool {
    let mut link = expr.peel_parens();
    while let Expr::MethodCall { target, name, .. } = link {
        match name.as_str() {
            "rotor" | "batch" | "combinations" | "permutations" => return true,
            method if keeps_containers(method) || takes_values(method) => {
                link = target.peel_parens();
            }
            _ => return false,
        }
    }
    false
}

/// The call `.map(BLOCK)` over Lists `.rotor` or `.batch` cut, reading
/// containers, when the block writes the items of a List it is given:
/// `@a.rotor(2).map({ .[0]++ })`.
// Cost: O(n), n = AST nodes of the call.
pub(super) fn cut_lists_written_by(target: &Expr, args: &[Expr]) -> Option<Expr> {
    let [block] = args else {
        return None;
    };
    let writes = match block {
        Expr::AnonSub {
            is_block: true,
            body,
            ..
        } => writes_element_of(body, "_"),
        Expr::Lambda { param, body, .. } => writes_element_of(body, param.trim_start_matches('@')),
        Expr::AnonSubParams {
            param_defs, body, ..
        } => param_defs.iter().any(|def| {
            writes_element_of(body, def.name.trim_start_matches('@')) || has_writable_part(def)
        }),
        _ => false,
    };
    (writes && cuts_lists(target))
        .then(|| containers_source(target))
        .flatten()
}

/// Whether the parameter `def` takes its value apart into a writable part.
// Cost: O(p), p = the parts.
pub(super) fn has_writable_part(def: &ParamDef) -> bool {
    def.sub_signature.as_ref().is_some_and(|parts| {
        parts
            .iter()
            .any(|part| part.traits.iter().any(|t| t == "rw" || t == "raw"))
    })
}

/// Whether the last method of the chain `expr` cuts its items into Lists.
// Cost: O(1).
fn answers_cut_lists(expr: &Expr) -> bool {
    matches!(expr.peel_parens(), Expr::MethodCall { name, .. }
        if matches!(name.as_str(), "rotor" | "batch"))
}

/// Whether `body` steps or assigns an element of the variable `name`, given
/// without its sigil (`$p[0]++`, `@p[1] = 9`), also through a loop or a `.map`
/// over it.
// Cost: O(n), n = AST nodes of the body.
pub(super) fn writes_element_of(body: &[Stmt], name: &str) -> bool {
    struct Writes<'a> {
        name: &'a str,
        found: bool,
    }
    impl Writes<'_> {
        fn is_element(&self, expr: &Expr) -> bool {
            matches!(expr.peel_parens(), Expr::Index { .. }) && self.is_named(expr)
        }
        fn is_named(&self, expr: &Expr) -> bool {
            matches!(expr.index_root(), Expr::Var(n) | Expr::ArrayVar(n) if n == self.name)
        }
        /// The variable itself, or a method that hands on its items.
        fn lists_named(&self, expr: &Expr) -> bool {
            let mut held = expr.peel_parens();
            loop {
                held = match held {
                    Expr::Var(n) | Expr::ArrayVar(n) => return n == self.name,
                    Expr::Contextualizer {
                        kind: ContextKind::List,
                        inner,
                    } => inner.peel_parens(),
                    Expr::MethodCall {
                        target, name, args, ..
                    } if args.is_empty()
                        && matches!(name.as_str(), "list" | "values" | "eager" | "cache") =>
                    {
                        target.peel_parens()
                    }
                    _ => return false,
                };
            }
        }
    }
    impl<'ast> Visit<'ast> for Writes<'_> {
        fn visit_expr(&mut self, expr: &'ast Expr) {
            self.found |= match expr {
                Expr::IndexAssign { target, .. } => self.is_named(target),
                Expr::CompoundAssign { target, .. } => self.is_element(target),
                Expr::Unary { op, expr: e, .. } | Expr::PostfixOp { op, expr: e } => {
                    matches!(op, TokenKind::PlusPlus | TokenKind::MinusMinus) && self.is_element(e)
                }
                // `.map({ $_ = 5 })`, `$p.grep({ .++ })`.
                Expr::MethodCall {
                    target, name, args, ..
                } => {
                    matches!(
                        name.as_str(),
                        "map" | "grep" | "first" | "deepmap" | "duckmap"
                    ) && self.lists_named(target)
                        && matches!(args.as_slice(), [block] if block_writes_items(block))
                }
                _ => false,
            };
            if !self.found {
                walk_expr(self, expr);
            }
        }
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            // `for .list { $_ = 5 }`, `for $p -> $x is rw { $x = 5 }`.
            if let Stmt::For {
                iterable,
                param_def,
                params_def,
                body,
                rw_block,
                ..
            } = stmt
                && self.lists_named(iterable)
            {
                self.found |= *rw_block
                    || super::body_scans::writes_topic(body)
                    || param_def.iter().chain(params_def).any(|def| {
                        def.sigilless || def.traits.iter().any(|t| t == "rw" || t == "raw")
                    });
            }
            if !self.found {
                walk_stmt(self, stmt);
            }
        }
    }
    let mut writes = Writes { name, found: false };
    for stmt in body {
        writes.visit_stmt(stmt);
    }
    writes.found
}

/// Whether `expr` is an array variable, also through the methods that answer
/// their invocant (`@a.list`).
// Cost: O(n), n = methods of the chain.
fn is_array_itself(expr: &Expr) -> bool {
    matches!(array_behind(expr), Expr::ArrayVar(_))
}

/// `expr` without the methods that answer an Array itself: `@a` of `@a.list`.
// Cost: O(n), n = methods of the chain.
pub(super) fn array_behind(expr: &Expr) -> &Expr {
    let mut expr = expr.peel_parens();
    while let Expr::MethodCall { target, name, .. } = expr
        && matches!(name.as_str(), "list" | "eager" | "cache")
    {
        expr = target.peel_parens();
    }
    expr
}

/// The methods whose row hands on the containers of the items it gets.
// Cost: O(1).
fn keeps_containers(method: &str) -> bool {
    matches!(
        method,
        "values"
            | "list"
            | "List"
            | "Seq"
            | "grep"
            | "head"
            | "skip"
            | "tail"
            | "reverse"
            | "sort"
            | "eager"
            | "cache"
            | "pairs"
            | "kv"
            | "deepmap"
            | "nodemap"
    )
}

/// Whether a `.sort` given `args` hands out the items it sorts: in their own
/// order, or by a block that compares two. A block that maps one item to its
/// key makes rakudo hand out copies ([`sorted_copies`]).
// Cost: O(1).
fn sorts_items(args: &[Expr]) -> bool {
    match args {
        [] => true,
        [by] => block_params(by) == Some(2),
        _ => false,
    }
}

/// The number of parameters the block `by` declares, `None` when it declares
/// none or is no block.
// Cost: O(1).
fn block_params(by: &Expr) -> Option<usize> {
    match by {
        Expr::AnonSubParams {
            params,
            is_whatever_code: false,
            declarator: RoutineDeclarator::PointyBlock | RoutineDeclarator::Block,
            ..
        } => Some(params.len()),
        _ => None,
    }
}

/// `@a.sort(*.key)` or `sort *.key, @a` with each item of the answer in a
/// container of its own, which a write changes instead of the array's.
// Cost: O(n), n = AST nodes of `list`.
pub(super) fn sorted_copies(list: &Expr) -> Option<Expr> {
    let (by, sorted) = match list.peel_parens() {
        Expr::MethodCall {
            target,
            name,
            args,
            modifier: None,
            quoted: false,
            ..
        } if *name == crate::sym!("sort") => match args.as_slice() {
            [by] => (by, target.as_ref()),
            _ => return None,
        },
        Expr::Call { name, args, .. } if *name == crate::sym!("sort") => match args.as_slice() {
            [by, sorted] => (by, sorted),
            _ => return None,
        },
        _ => return None,
    };
    if !is_array_itself(sorted) {
        return None;
    }
    // How many items a routine in a variable takes is known when it runs.
    if matches!(by, Expr::CodeVar(_) | Expr::Var(_)) {
        let items = Expr::MethodCall {
            target: Box::new(call_helper(CELLS, array_behind(sorted).clone())),
            name: crate::sym!("sort"),
            args: vec![by.clone()],
            modifier: None,
            quoted: false,
            sugar: false,
        };
        return Some(Expr::Call {
            name: Symbol::intern(SORTED_ITEMS),
            args: vec![by.clone(), items],
            listop: false,
        });
    }
    let maps = match block_params(by) {
        Some(count) => count == 1,
        None => denotes_block(by),
    };
    maps.then(|| call_helper(COPIES, list.clone()))
}

/// `name(list)`, for the runtime routine `name`.
// Cost: O(1).
fn call_helper(name: &str, list: Expr) -> Expr {
    Expr::Call {
        name: Symbol::intern(name),
        args: vec![list],
        listop: false,
    }
}

/// The list argument of `reverse(@a)`, reading containers.
// Cost: O(n), n = AST nodes of `list`.
fn containers_arg(list: &Expr) -> Option<Expr> {
    match list {
        _ if is_array_itself(list) => Some(cells_of(array_behind(list), HeldCells::ListedSeq)),
        _ => containers_source(list),
    }
}

/// The call standing for the block of a `.map` whose invocant may be an object
/// with a `.map` of its own: the block as written, and the one handing out
/// containers.
const OWN_MAP_BLOCK: &str = "__mutsu_own_map_block";

// Cost: O(n), n = AST nodes of `block`.
fn either_block(block: &Expr, containers: Expr) -> Expr {
    Expr::Call {
        name: Symbol::intern(OWN_MAP_BLOCK),
        args: vec![block.clone(), containers],
        listop: false,
    }
}

/// The two blocks of a call [`either_block`] builds.
// Cost: O(1).
pub(super) fn own_map_blocks(arg: &Expr) -> Option<(&Expr, &Expr)> {
    let Expr::Call { name, args, .. } = arg else {
        return None;
    };
    match args.as_slice() {
        [block, containers] if name.as_str() == OWN_MAP_BLOCK => Some((block, containers)),
        _ => None,
    }
}

/// [`container_block`] for the invocant `target`.
// Cost: O(n), n = AST nodes of the block and of the chain.
fn container_block_of(target: &Expr, block: &Expr) -> Option<Expr> {
    let containers = container_block(block)?;
    Some(if is_known_list(target) {
        containers
    } else {
        either_block(block, containers)
    })
}

/// Whether the block `block` of a `.map` can write the item it is given: it
/// stores into its topic, or has a parameter that binds the container.
// Cost: O(n), n = AST nodes of the block.
pub(super) fn block_writes_items(block: &Expr) -> bool {
    match block {
        Expr::AnonSub {
            body,
            is_block: true,
            ..
        } => super::body_scans::writes_topic(body),
        Expr::AnonSubParams {
            param_defs, is_rw, ..
        } if denotes_block(block) => {
            *is_rw
                || param_defs
                    .iter()
                    .any(|def| def.sigilless || def.traits.iter().any(|t| t == "rw" || t == "raw"))
        }
        _ => false,
    }
}

/// The invocant `list` of a `.map` whose block writes its items, reading the
/// containers of what a method call handed it. `None` for a variable, whose
/// containers `.map` reads itself.
// Cost: O(n), n = AST nodes of `list`.
pub(super) fn chained_items(list: &Expr) -> Option<Expr> {
    matches!(
        list.peel_parens(),
        Expr::MethodCall { .. } | Expr::Call { .. } | Expr::HyperMethodCall { .. }
    )
    .then(|| containers_source(list))
    .flatten()
}

/// An argument of `map BLOCK, LISTS` whose block writes the items: as
/// [`chained_items`], and a slice hands out its elements.
// Cost: O(n), n = AST nodes of `list`.
pub(super) fn written_items(list: &Expr) -> Option<Expr> {
    if is_slice(list.peel_parens()) {
        return keeping_slices(list.peel_parens());
    }
    chained_items(list)
}

impl super::Compiler {
    /// The `lists` of a `map`, `grep` or `first` handing out the containers of
    /// their items if `block` writes those, and Pairs that share the values'
    /// containers of a hash if the unit writes some `.value`. `None` when each
    /// list does so as it is.
    // Cost: that of `core_list_cells` for each list; O(n) more, n = AST nodes
    // of the block.
    pub(super) fn lists_of_written_items(&self, block: &Expr, lists: &[Expr]) -> Option<Vec<Expr>> {
        let writes = block_writes_items(block);
        let cells: Vec<Option<Expr>> = lists
            .iter()
            .map(|list| {
                writes
                    .then(|| self.core_list_cells(list, written_items))
                    .flatten()
                    .or_else(|| {
                        // One of several hashes is an item itself.
                        (self.unit_writes.pair_values && lists.len() == 1 && names_a_hash(list))
                            .then(|| pairs_source(list, "map"))
                            .flatten()
                    })
            })
            .collect();
        cells.iter().any(Option::is_some).then(|| {
            lists
                .iter()
                .zip(cells)
                .map(|(list, cells)| cells.unwrap_or_else(|| list.clone()))
                .collect()
        })
    }
}

/// Whether the chain `expr` starts at an array, a hash or a list literal, so no
/// link of it is an object with methods of its own.
// Cost: O(d), d = length of the chain.
fn is_known_list(expr: &Expr) -> bool {
    let mut link = expr.peel_parens();
    while let Expr::MethodCall { target, .. } = link {
        link = target.peel_parens();
    }
    matches!(
        link,
        Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::ArrayLiteral(_)
    )
}

fn denotes_block(expr: &Expr) -> bool {
    matches!(
        expr,
        // `*[0]`: the element of the item it is given.
        Expr::WhateverCurry(..)
            | Expr::AnonSub { is_block: true, .. }
            | Expr::AnonSubParams {
                is_whatever_code: false,
                declarator: crate::ast::RoutineDeclarator::PointyBlock,
                ..
            }
    )
}

/// The `.map` block `block` with its value handed out as a container, or `None`
/// when its value is not one.
// Cost: O(n), n = AST nodes of the block.
fn container_block(block: &Expr) -> Option<Expr> {
    let mut block = match block {
        // `*.[0]`, `*.name`: what other bodies answer is a value.
        Expr::WhateverCurry(body, _)
            if matches!(body.as_ref(), Expr::Index { .. } | Expr::MethodCall { .. }) =>
        {
            crate::whatever_curry::build_closure(body)
        }
        _ => block.clone(),
    };
    match &mut block {
        Expr::Lambda { body, .. } => *body = container_body(body, &[], true)?,
        Expr::AnonSub { body, is_rw, .. } => *body = container_body(body, &[], *is_rw)?,
        Expr::AnonSubParams {
            body,
            param_defs,
            is_rw,
            ..
        } => {
            let defs: Vec<&ParamDef> = param_defs.iter().collect();
            *body = container_body(body, &defs, *is_rw)?;
        }
        _ => return None,
    }
    Some(block)
}

/// `body` with the value of its last statement handed out as a container.
// Cost: O(n), n = AST nodes of `body`.
// ast-walkers: allow -- a rewrite along one path, from a block down to its value
fn container_body(body: &[Stmt], params: &[&ParamDef], rw_block: bool) -> Option<Vec<Stmt>> {
    let (last, front) = body.split_last()?;
    let last = match last {
        Stmt::Expr(value) => Stmt::Expr(container_value(value, params, rw_block)?),
        Stmt::If {
            then_branch,
            else_branch,
            ..
        } => {
            let new_then = container_body(then_branch, params, rw_block);
            let new_else = container_body(else_branch, params, rw_block);
            if new_then.is_none() && new_else.is_none() {
                return None;
            }
            let mut last = last.clone();
            if let Stmt::If {
                then_branch,
                else_branch,
                ..
            } = &mut last
            {
                if let Some(new) = new_then {
                    *then_branch = new;
                }
                if let Some(new) = new_else {
                    *else_branch = new;
                }
            }
            last
        }
        _ => return None,
    };
    Some(front.iter().cloned().chain(std::iter::once(last)).collect())
}

/// `value` as `|(value,)` when it denotes a container the block did not make:
/// the topic, a writable parameter, an element, a Pair's value.
// Cost: O(n), n = AST nodes of `value`.
// ast-walkers: allow -- a rewrite along one path, from a block down to its value
fn container_value(value: &Expr, params: &[&ParamDef], rw_block: bool) -> Option<Expr> {
    match value {
        Expr::Var(name) => {
            let holds_container = match params.iter().find(|def| def.name == *name) {
                Some(def) => rw_block || def.traits.iter().any(|t| t == "rw" || t == "raw"),
                None => name == "_",
            };
            if !holds_container {
                return None;
            }
        }
        Expr::Index { index, .. } if is_plain_index(index) => {}
        Expr::MethodCall {
            name,
            args,
            modifier: None,
            quoted: false,
            ..
        } if args.is_empty() && !answers_value(name.as_str()) => {}
        Expr::Grouped(inner) => return container_value(inner, params, rw_block),
        // `{ x => $_ }`: the Pair holds the container.
        Expr::Binary {
            op: TokenKind::FatArrow,
            right,
            ..
        } if matches!(right.as_ref(), Expr::Var(_)) => {
            return container_value(right, params, rw_block).map(|_| value.clone());
        }
        Expr::Ternary {
            cond,
            then_expr,
            else_expr,
        } => {
            let new_then = container_value(then_expr, params, rw_block);
            let new_else = container_value(else_expr, params, rw_block);
            if new_then.is_none() && new_else.is_none() {
                return None;
            }
            return Some(Expr::Ternary {
                cond: cond.clone(),
                then_expr: new_then.map_or_else(|| then_expr.clone(), Box::new),
                else_expr: new_else.map_or_else(|| else_expr.clone(), Box::new),
            });
        }
        _ => return None,
    }
    Some(Expr::Unary {
        op: TokenKind::Pipe,
        expr: Box::new(Expr::Grouped(Box::new(Expr::ArrayLiteral(vec![
            value.clone(),
        ])))),
        word: false,
    })
}

/// Whether the method `name` of the block's item answers a value of its own,
/// so that no container is lost with it: an accessor has another name.
// Cost: O(1).
fn answers_value(name: &str) -> bool {
    matches!(
        name,
        "Str"
            | "Int"
            | "Num"
            | "Rat"
            | "Numeric"
            | "Bool"
            | "chars"
            | "uc"
            | "lc"
            | "succ"
            | "pred"
            | "abs"
            | "elems"
            | "key"
            | "raku"
            | "gist"
            | "words"
            | "lines"
            | "comb"
            | "trim"
            | "chomp"
            | "WHAT"
            | "new"
            | "clone"
            | "defined"
            | "so"
            | "not"
            | "list"
            | "List"
            | "Array"
            | "Seq"
            | "Slip"
            | "keys"
            | "pairs"
            | "kv"
            | "values"
            | "sort"
            | "reverse"
            | "flat"
    )
}

/// Whether the subscript `index` names elements without running code: a literal,
/// a variable, or a list of these.
// Cost: O(n), n = items of the list.
fn is_plain_index(index: &Expr) -> bool {
    let names_one = |item: &Expr| matches!(item, Expr::Literal(_) | Expr::Var(_));
    names_one(index) || matches!(index, Expr::ArrayLiteral(items) if items.iter().all(names_one))
}
