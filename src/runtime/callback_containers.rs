//! Which callbacks of `.map` need the containers of an Array's elements, not
//! their values: `@a.map(-> \x { x = 7 })` writes `@a`.
//!
//! Handing out a container turns the array's element into a cell for good, so
//! a body that only reads the parameter's value keeps getting values.

use crate::ast::{Expr, PhaserKind, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt};
use crate::token_kind::TokenKind;
use crate::value::{SubData, Value, ValueView};

/// Whether `data`, the callback of a `.map` over an Array, binds a sigilless
/// parameter or a capture (`-> \x`, `-> |c`) whose container its body may
/// write or hand on, or a `$x is rw` / `$x is raw` one it hands on: what such
/// a body with one parameter only writes goes back to the array by value
/// (`eval_map_over_items_rw_into`).
// Cost: O(p * n), p = parameters, n = AST nodes of the body.
pub(crate) fn callback_needs_element_cells(data: &SubData) -> bool {
    // Only a lone parameter has its value read back after the call.
    let lone = data.param_defs.len() == 1;
    // An `is copy` parameter is bound by a real call, which refuses a value
    // for an `is rw` one.
    let real_call = data
        .param_defs
        .iter()
        .any(|pd| pd.traits.iter().any(|t| t == "copy"));
    if closure_writes_topic(data)
        || data
            .compiled_code
            .as_ref()
            .is_some_and(|code| code.changes_mapped_array)
    {
        return true;
    }
    data.param_defs.iter().any(|pd| {
        let writable = pd.traits.iter().any(|t| t == "rw" || t == "raw");
        !pd.named
            && (pd.sigilless || writable && !pd.name.starts_with(['@', '%', '&']))
            && (real_call || uses_container(&data.body, &pd.name, pd.sigilless, lone))
    })
}

/// Whether the block `data` takes its element as `$_` and makes a block that
/// writes the topic (`@a.map: { start { $_++ } }`). That block may run after
/// the callback has returned, when no value is written back any more.
// Cost: O(c * n), c = blocks made in the body, n = instructions of each that
// names the topic.
pub(crate) fn closure_writes_topic(data: &SubData) -> bool {
    super::resolution_map_grep::implicit_topic_block(data)
        && data.compiled_code.as_ref().is_some_and(|code| {
            !code.is_routine
                && code
                    .closure_compiled_codes
                    .iter()
                    .any(|made| writes_outer_topic(made))
        })
}

/// Whether a block of code `code`, or one made in it, writes or binds the `$_`
/// around it.
// Cost: O(c * n), as [`closure_writes_topic`].
fn writes_outer_topic(code: &crate::opcode::CompiledCode) -> bool {
    use crate::opcode::OpCode;
    let topic = crate::symbol::wk::topic();
    if code.is_routine || code.locals_sym.contains(&topic) || !code.reads_topic {
        return false;
    }
    code.writes_topic
        || code.ops.windows(2).any(|ops| {
            matches!(ops, [OpCode::WrapVarRef { name_idx, .. }, OpCode::MarkBindContext]
                if code.const_sym(*name_idx) == topic)
        })
        || code
            .closure_compiled_codes
            .iter()
            .any(|made| writes_outer_topic(made))
}

/// Whether `func`, the callback of a `.map` or `.grep` over the Array
/// `source`, may write elements that have a declared type or default. It is handed their
/// containers, which check and convert what is stored; the values an untyped
/// array's callback leaves in `$_` are put back as they are.
// Cost: O(p), p = parameters; O(n) more for a callback without compiled code,
// n = AST nodes of the body.
pub(crate) fn callback_writes_typed_elements(source: &Value, func: &Value) -> bool {
    let typed = match source.view() {
        ValueView::Array(data, _) => {
            // A `Nil` stored into an element resets it to the default.
            data.default.is_some()
                || data
                    .value_type
                    .as_deref()
                    .is_some_and(|ty| !matches!(ty, "" | "Any" | "Mu"))
        }
        _ => false,
    };
    if !typed {
        return false;
    }
    let ValueView::Sub(data) = func.view() else {
        return false;
    };
    match &data.compiled_code {
        Some(code) if code.writes_topic => return true,
        Some(_) => {}
        None if crate::compiler::body_scans::writes_topic(&data.body) => return true,
        None => {}
    }
    data.param_defs
        .iter()
        .any(|pd| !pd.named && pd.traits.iter().any(|t| t == "rw" || t == "raw"))
}

/// Whether `func`, called on each element of a hyper (`@a>>.&{ $_++ }`), may
/// write the element or hand its container on: it writes the topic, or its
/// first positional parameter is `is rw`, `is raw` or a term. A block that
/// passes its topic to a routine (`{ inc($_) }`) hands it on.
// Cost: O(p + n), p = parameters, n = instructions of the block (AST nodes of
// one without compiled code); that for each candidate of a multi.
pub(crate) fn hyper_callback_takes_containers(func: &Value) -> bool {
    let ValueView::Sub(data) = func.view() else {
        return false;
    };
    if let Some(candidates) = crate::vm::vm_call_func_ops::dispatcher_candidates(&data) {
        return candidates.iter().any(hyper_callback_takes_containers);
    }
    if let Some(first) = data.param_defs.iter().find(|pd| !pd.named) {
        return first.sigilless || first.traits.iter().any(|t| t == "rw" || t == "raw");
    }
    match &data.compiled_code {
        Some(code) => code.writes_topic || passes_topic(code) || closure_writes_topic(&data),
        None => crate::compiler::body_scans::writes_topic(&data.body),
    }
}

/// Whether the block passes the variable `$_` itself to a routine.
// Cost: O(n), n = instructions.
fn passes_topic(code: &crate::opcode::CompiledCode) -> bool {
    let topic = crate::symbol::wk::topic();
    code.ops.iter().any(|op| {
        matches!(op, crate::opcode::OpCode::WrapVarRef { name_idx, .. }
            if code.const_sym(*name_idx) == topic)
    })
}

/// Whether `func`, the callback of a `.map`, may write the element it is called
/// on or hand its container on, as [`hyper_callback_takes_containers`] and by
/// answering it (`{ $_ }`) or closing over it. A callback without compiled code
/// may.
// Cost: O(p + n), p = parameters, n = instructions.
pub(crate) fn map_callback_takes_containers(func: &Value) -> bool {
    use crate::opcode::OpCode;
    let ValueView::Sub(data) = func.view() else {
        return true;
    };
    let Some(code) = &data.compiled_code else {
        return true;
    };
    hyper_callback_takes_containers(func)
        || data.param_defs.iter().any(|pd| {
            pd.sigilless || pd.slurpy || pd.traits.iter().any(|t| t == "rw" || t == "raw")
        })
        || code.ops.iter().any(|op| {
            matches!(
                op,
                OpCode::WrapVarRef { .. }
                    | OpCode::CaptureVarCell
                    | OpCode::MakeAnonSub(..)
                    | OpCode::MakeAnonSubParams(..)
                    | OpCode::MakeLambda(..)
                    | OpCode::MakeBlockClosure(..)
                    | OpCode::MakeGather(..)
            )
        })
}

/// Whether none of `args` is a container or `Iterable`: with either among
/// them, every element of a `*@x` gets a container of its own. A call site
/// marked bare still asks, since the value of a constant, a topic or a
/// routine's result is known only here.
// Cost: O(a), a = arguments.
pub(crate) fn all_bare_scalars(args: &[Value]) -> bool {
    !args.iter().any(|arg| {
        arg.is_container_ref()
            || arg.is_varref()
            || arg.is_proxy_value()
            || crate::vm::vm_item_arg_container::is_iterable_item(arg)
    })
}

/// What a callback is told of `chunk`, the elements one call of it gets:
/// those of an `immutable` source (a `List`, not an Array) have no container,
/// so a `*@x` holds the bare values unless one of them is flattened into it.
// Cost: O(c), c = elements of the chunk.
pub(crate) fn bare_chunk(immutable: bool, chunk: &[Value]) -> crate::opcode::BareArgs {
    crate::opcode::BareArgs {
        positional: immutable && all_bare_scalars(chunk),
        named: false,
    }
}

/// Whether `body` uses the parameter `name` for anything but its value; a
/// write to a `$x` counts as a use of the value if it is the `lone` parameter.
// Cost: O(n), n = AST nodes of the body.
fn uses_container(body: &[Stmt], name: &str, sigilless: bool, lone: bool) -> bool {
    let mut scan = ContainerUse {
        name: name.trim_start_matches('\\'),
        sigilless,
        writes_count: sigilless || !lone,
        in_closure: false,
        found: false,
        value_reads: Vec::new(),
    };
    for stmt in body {
        scan.visit_stmt(stmt);
        if scan.found {
            return true;
        }
    }
    false
}

struct ContainerUse<'a> {
    name: &'a str,
    /// `\x`, spelled as a bare word; else `$x`, a variable.
    sigilless: bool,
    /// A write is a use of the container.
    writes_count: bool,
    /// Inside a closure the body makes, which may outlive the call: any use
    /// there is one of the container.
    in_closure: bool,
    found: bool,
    /// The operands seen so far that name the parameter and are only read for
    /// its value.
    value_reads: Vec<*const Expr>,
}

impl ContainerUse<'_> {
    // Cost: O(d), d = nested parentheses.
    fn note_value_read(&mut self, operand: &Expr) {
        if self.is_param(operand) {
            self.value_reads.push(std::ptr::from_ref(operand));
        }
    }

    // Cost: O(d), d = nested parentheses.
    fn is_param(&self, expr: &Expr) -> bool {
        match expr.peel_parens() {
            Expr::BareWord(name) if self.sigilless => name.trim_start_matches('\\') == self.name,
            Expr::Var(name) if !self.sigilless => name == self.name,
            _ => false,
        }
    }
}

/// An infix operator that reads the values of its operands.
// Cost: O(1).
fn reads_values(op: &TokenKind) -> bool {
    matches!(
        op,
        TokenKind::Plus
            | TokenKind::Minus
            | TokenKind::Star
            | TokenKind::Slash
            | TokenKind::Percent
            | TokenKind::PercentPercent
            | TokenKind::StarStar
            | TokenKind::Tilde
            | TokenKind::EqEq
            | TokenKind::BangEq
            | TokenKind::Lt
            | TokenKind::Lte
            | TokenKind::Gt
            | TokenKind::Gte
    )
}

/// A method that answers from the value of its invocant alone.
// Cost: O(1).
fn reads_invocant_value(name: &str) -> bool {
    matches!(
        name,
        "Int"
            | "Num"
            | "Str"
            | "Bool"
            | "Numeric"
            | "Stringy"
            | "gist"
            | "raku"
            | "abs"
            | "chars"
            | "comb"
            | "contains"
            | "defined"
            | "elems"
            | "ends-with"
            | "fc"
            | "fmt"
            | "index"
            | "key"
            | "lc"
            | "name"
            | "ord"
            | "sqrt"
            | "split"
            | "starts-with"
            | "substr"
            | "tc"
            | "trim"
            | "uc"
            | "words"
            | "^name"
    )
}

impl<'ast> Visit<'ast> for ContainerUse<'_> {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if !self.found {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.found {
            return;
        }
        if self.is_param(expr) {
            self.found |= !self.value_reads.contains(&std::ptr::from_ref(expr));
            return;
        }
        if matches!(
            expr,
            Expr::AnonSub { .. }
                | Expr::AnonSubParams { .. }
                | Expr::Lambda { .. }
                | Expr::Gather(_)
        ) {
            let outer = std::mem::replace(&mut self.in_closure, true);
            walk_expr(self, expr);
            self.in_closure = outer;
            return;
        }
        match expr {
            _ if self.in_closure => {}
            Expr::Binary {
                left, op, right, ..
            } if reads_values(op) => {
                self.note_value_read(left);
                self.note_value_read(right);
            }
            Expr::Unary { expr: operand, .. } | Expr::PostfixOp { expr: operand, .. }
                if !self.writes_count =>
            {
                self.note_value_read(operand);
            }
            Expr::MethodCall { target, name, .. } if reads_invocant_value(name.as_str()) => {
                self.note_value_read(target);
            }
            _ => {}
        }
        walk_expr(self, expr);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        self.found |= (self.writes_count || self.in_closure)
            && matches!(kind, NameKind::AssignTarget | NameKind::Term)
            && name.trim_start_matches('\\') == self.name;
    }
}

/// The result of one call of `callable` as a loop keeps it that reads its
/// results after the last call: the value, where every call answers the one
/// container it stored into ([`CompiledCode::answers_stored_capture`]).
///
/// [`CompiledCode::answers_stored_capture`]: crate::opcode::CompiledCode::answers_stored_capture
// Cost: O(1) unless the call answered a container; O(k) then, k = the body's
// opcodes.
pub(crate) fn kept_result(callable: &Value, result: Value) -> Value {
    if result.is_container_ref()
        && let ValueView::Sub(data) = callable.view()
        && let Some(cc) = data.compiled_code.as_ref()
        && cc.answers_stored_capture()
    {
        return result.deref_container();
    }
    result
}

/// Whether the callback `data` answers the container of a variable around it
/// ([`CompiledCode::answers_read_capture`]): `$_++ for @a.map({ $k })` writes
/// `$k`. The inline loops compile the body to a value, so they leave such a
/// callback to a real call. A `NEXT` phaser runs in the inline loops only.
///
/// [`CompiledCode::answers_read_capture`]: crate::opcode::CompiledCode::answers_read_capture
// Cost: O(k), k = the body's ops.
pub(crate) fn hands_out_capture(data: &SubData) -> bool {
    data.compiled_code
        .as_ref()
        .is_some_and(|cc| cc.answers_read_capture())
        && !data.body.iter().any(|stmt| {
            matches!(
                stmt,
                Stmt::Phaser {
                    kind: PhaserKind::Next,
                    ..
                }
            )
        })
}

impl crate::runtime::Interpreter {
    /// Call `callable`, a block whose `$_` is the element, on `element`: the
    /// result, and what the block left in an element that had no container of
    /// its own. The block works on a container, so a write counts however it
    /// is spelled, and also when `next` or `last` ends the call.
    // Cost: O(1) beyond the call.
    pub(crate) fn call_block_on_element(
        &mut self,
        callable: Value,
        element: Value,
    ) -> (Result<Value, crate::value::RuntimeError>, Option<Value>) {
        let immutable = matches!(callable.view(), ValueView::Sub(data)
            if data.compiled_code.as_ref().is_some_and(|cc| cc.immutable_topic));
        if immutable || element.is_container_ref() || element.is_proxy_value() {
            return (self.call_sub_value(callable, vec![element]), None);
        }
        let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(element));
        let hands_out = matches!(callable.view(), ValueView::Sub(data)
            if hands_out_capture(&data));
        let argument = vec![Value::container_ref(cell.clone())];
        let result = if hands_out {
            self.vm_call_on_value(callable, argument, None)
        } else {
            self.call_sub_value(callable, argument)
                .map(|v| v.deref_container())
        };
        (result, Some(cell.load()))
    }
}
