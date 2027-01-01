//! Operands a later operand of the same call or operator writes (#23322).
//!
//! rakudo passes a variable operand as its container, so `f($n, g())` hands
//! `f` the value `$n` holds once `g` ran. mutsu pushes the value when the
//! operand is reached. Where a later operand can write the variable, the
//! compiler reads the operand again after the last one and puts it in the
//! earlier one's place on the stack ([`OpCode::ReplaceBelow`]); every other
//! operand list compiles as it did.
//!
//! A later operand can write a variable in its own text (`$n, ++$n`), or by
//! running code that captured the variable. For the second the compiler scans
//! the unit once for the variables its routines and closures write.

use crate::ast::{AssignOp, Expr, ParamDef, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_param, walk_stmt};
use crate::opcode::OpCode;
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;
use std::borrow::Cow;
use std::collections::hash_map::Entry;
use std::collections::{HashMap, HashSet};

use super::Compiler;
use super::container_choice::Choice;
use crate::lvalue_call::{LvalueCall, classify};

/// The variables a tree writes, by the key [`operand_key`] gives a read.
#[derive(Default)]
struct WriteScan {
    written: HashSet<String>,
    declared: HashSet<String>,
    /// The scalars one of which is bound to the other (`$y := $x`), callables
    /// included: a write to either changes both.
    aliased: HashSet<String>,
    /// Every scalar declared with a `:=`, whatever it is bound to.
    bound: HashSet<String>,
    /// Whether the tree writes the `.value` of something that may be a Pair.
    pair_values: bool,
    /// Whether a class or role of the tree declares a method `map`.
    own_map: bool,
    /// The public scalar attributes the tree declares, with whether one of the
    /// name is `is rw` and whether one is not.
    attributes: HashMap<String, (bool, bool)>,
    /// The names of the methods the tree declares.
    methods: HashSet<String>,
    /// Whether the tree augments a class.
    augments: bool,
    /// The `is rw` scalar attributes each class of the tree declares, by the
    /// last part of the class's name; those all of them have when several
    /// share it.
    class_rw: HashMap<String, HashSet<String>>,
    /// The class being read: whether it is declared `is rw`, and the `is rw`
    /// attributes it has.
    in_rw_class: bool,
    own_rw: HashSet<String>,
    /// The subs of the tree named like a core routine.
    core_named: HashSet<Symbol>,
    /// Collects what the callables of the tree write to variables of their
    /// surroundings, not what the tree itself writes.
    captured_only: bool,
}

impl WriteScan {
    /// Record what `walk` finds inside a callable: the writes to a name the
    /// callable declares itself stay inside it.
    fn callable(&mut self, walk: impl FnOnce(&mut Self)) {
        let mut inner = Self::default();
        walk(&mut inner);
        let Self {
            written,
            declared,
            aliased,
            bound,
            pair_values,
            own_map,
            attributes,
            methods,
            augments,
            class_rw,
            core_named,
            ..
        } = inner;
        self.augments |= augments;
        self.core_named.extend(core_named);
        for (class, own) in class_rw {
            self.add_class(class, own);
        }
        for (name, (rw, ro)) in attributes {
            let known = self.attributes.entry(name).or_default();
            *known = (known.0 | rw, known.1 | ro);
        }
        self.methods.extend(methods);
        self.pair_values |= pair_values;
        self.own_map |= own_map;
        self.aliased.extend(aliased);
        self.bound.extend(bound);
        self.written
            .extend(written.into_iter().filter(|name| !declared.contains(name)));
    }

    // Cost: O(a), a = attributes of the class.
    fn add_class(&mut self, class: String, own: HashSet<String>) {
        match self.class_rw.entry(class) {
            Entry::Occupied(mut known) => known.get_mut().retain(|name| own.contains(name)),
            Entry::Vacant(place) => {
                place.insert(own);
            }
        }
    }

    /// Record `name := source`.
    // Cost: O(|name|).
    fn alias(&mut self, name: &str, source: &Expr) {
        let mut source = source.peel_parens();
        while let Expr::Index { target, .. } = source {
            source = target.peel_parens();
        }
        if let Some(key) = operand_key(source) {
            self.aliased.insert(name.to_string());
            self.aliased.insert(key);
        }
    }

    fn write(&mut self, target: &Expr) {
        self.pair_values |= is_pair_value(target);
        if self.captured_only {
            return;
        }
        let mut target = target.peel_parens();
        while let Expr::Index { target: base, .. } = target {
            target = base.peel_parens();
        }
        if let Some(key) = operand_key(target).or_else(|| accessor_key(target)) {
            self.written.insert(key);
        }
    }
}

/// Whether `expr` is `X.value`, for an X other than `self`.
// Cost: O(1), plus the parentheses around `expr`.
fn is_pair_value(expr: &Expr) -> bool {
    matches!(expr.peel_parens(), Expr::MethodCall { target, name, args, .. }
        if args.is_empty()
            && *name == crate::sym!("value")
            && !matches!(target.as_ref(), Expr::BareWord(word) if word == "self"))
}

/// Whether the routine `name` is an atomic operation that writes the variable
/// it is given first. A fetch only reads it.
// Cost: O(l), l = length of the name.
fn writes_first_argument(name: &str) -> bool {
    match name {
        "cas" | "atomic-assign" => true,
        "atomic-fetch" | "prefix:<⚛>" | "__mutsu_atomic_fetch_var" => false,
        _ => {
            name.starts_with("__mutsu_atomic_")
                || name.starts_with("__mutsu_cas_")
                || Compiler::int_atomic_routine(name).is_some()
                || (name.contains('⚛') && name.contains("fix:<"))
        }
    }
}

/// The key of the attribute an argument-less call `$c.v` may answer the
/// container of: `.v()`, whatever the invocant.
// Cost: O(l), l = length of the name.
pub(super) fn accessor_key(expr: &Expr) -> Option<String> {
    match expr {
        Expr::MethodCall { name, args, .. }
            if args.is_empty() && Compiler::is_accessor_shaped_arg(expr) =>
        {
            Some(format!(".{name}()"))
        }
        _ => None,
    }
}

/// The attribute `x` of a direct read of `$.x`, itemized or not. The twigil
/// calls the accessor, so what it answers is taken once: the container of an
/// `is rw` attribute, the value of any other.
// Cost: O(d), d = the itemizers around the name.
// ast-walkers: allow -- it peels the itemizers around one name; any other node is no such read
pub(super) fn twigil_accessor(expr: &Expr) -> Option<&str> {
    match expr.peel_parens() {
        Expr::Var(name) if Compiler::is_dot_twigil_scalar(name) => Some(&name[1..]),
        Expr::Itemize(item)
        | Expr::Contextualizer {
            kind: crate::ast::ContextKind::Item,
            inner: item,
        } => twigil_accessor(item),
        Expr::MethodCall {
            target, name, args, ..
        } if *name == crate::sym!("item") && args.is_empty() => twigil_accessor(target),
        _ => None,
    }
}

/// The call `self.x` that `$.x` stands for.
// Cost: O(l), l = length of the name.
pub(super) fn twigil_call(attribute: &str) -> Expr {
    Expr::MethodCall {
        target: Box::new(Expr::BareWord("self".to_string())),
        name: crate::symbol::Symbol::intern(attribute),
        args: Vec::new(),
        modifier: None,
        quoted: false,
        sugar: false,
    }
}

/// The key of a variable: its bare name for a scalar, with the sigil for an
/// array or a hash.
// Cost: O(|name|).
fn operand_key(expr: &Expr) -> Option<String> {
    let read = match expr {
        // The read half of `$x += v`.
        Expr::Unary {
            op: TokenKind::MetaAssignIdentity(_),
            expr,
            ..
        } => expr.as_ref(),
        _ => expr,
    };
    match read {
        Expr::Var(name) => Some(name.clone()),
        Expr::ArrayVar(name) => Some(format!("@{name}")),
        Expr::HashVar(name) => Some(format!("%{name}")),
        _ => None,
    }
}

impl<'ast> Visit<'ast> for WriteScan {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        // `$_++ for %h.sort>>.value`
        if let Stmt::For { iterable, .. } = stmt {
            self.pair_values |= matches!(iterable.peel_parens(),
                Expr::HyperMethodCall { name, .. } if *name == crate::sym!("value"));
        }
        // An exported one is the meaning of its name wherever the unit imports
        // it.
        if let Stmt::SubDecl {
            name,
            is_export: false,
            ..
        } = stmt
            && name.with_str(is_hideable_core_routine)
        {
            self.core_named.insert(*name);
        }
        self.augments |= matches!(stmt, Stmt::AugmentClass { .. });
        if let Stmt::MethodDecl { name, .. } = stmt {
            self.own_map |= *name == crate::sym!("map");
            self.methods.insert(name.resolve());
        }
        if let Stmt::HasDecl {
            name,
            is_public: true,
            is_rw,
            is_readonly,
            ..
        } = stmt
        {
            let rw = *is_rw || self.in_rw_class && !is_readonly;
            let known = self.attributes.entry(name.resolve()).or_default();
            *known = (known.0 | rw, known.1 | !rw);
            if rw {
                self.own_rw.insert(name.resolve());
            }
        }
        if let Stmt::ClassDecl {
            name, class_is_rw, ..
        } = stmt
        {
            let outer = std::mem::replace(&mut self.in_rw_class, *class_is_rw);
            let outer_rw = std::mem::take(&mut self.own_rw);
            walk_stmt(self, stmt);
            self.in_rw_class = outer;
            let own = std::mem::replace(&mut self.own_rw, outer_rw);
            name.with_str(|name| self.add_class(last_part(name).to_string(), own));
            return;
        }
        match stmt {
            Stmt::SubDecl { .. } | Stmt::MethodDecl { .. } => {
                self.callable(|inner| walk_stmt(inner, stmt));
            }
            _ => {
                match stmt {
                    Stmt::VarDecl {
                        name,
                        expr,
                        marks,
                        bind,
                        ..
                    } if marks.bound || bind.is_some() => {
                        if !name.starts_with(['@', '%', '&', '\\']) {
                            self.bound.insert(name.clone());
                        }
                        self.alias(name, expr);
                    }
                    Stmt::Assign {
                        name,
                        expr,
                        op: AssignOp::Bind,
                        ..
                    } => self.alias(name, expr),
                    _ => {}
                }
                walk_stmt(self, stmt);
            }
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        match expr {
            Expr::Block(_)
            | Expr::AnonSub { .. }
            | Expr::AnonSubParams { .. }
            | Expr::Lambda { .. }
            | Expr::Gather(_) => {
                self.callable(|inner| walk_expr(inner, expr));
                return;
            }
            Expr::IndexAssign { target, .. }
            | Expr::CompoundAssign { target, .. }
            | Expr::PostfixOp {
                op: TokenKind::PlusPlus | TokenKind::MinusMinus,
                expr: target,
            }
            | Expr::Unary {
                op: TokenKind::PlusPlus | TokenKind::MinusMinus,
                expr: target,
                ..
            } => self.write(target),
            // `atomic-fetch-add($i, 3)`, `$i⚛++`, `cas($x, 1, 2)`
            Expr::Call { name, args, .. }
                if !self.captured_only && writes_first_argument(name.as_str()) =>
            {
                match args.first() {
                    // The atomic helpers take the variable by its name.
                    Some(Expr::Literal(var)) => {
                        if let Some(var) = var.as_str() {
                            self.written.insert(var.to_string());
                        }
                    }
                    Some(target) => self.write(target),
                    None => {}
                }
            }
            // `$c.v = 7`
            Expr::LvalueCall { form, args } => {
                if let Some(LvalueCall::AssignMethod(call)) = classify(form.name(), args)
                    && let Expr::Literal(method) = call.method
                    && let Some(method) = method.as_str()
                {
                    self.pair_values |= method == "value"
                        && !matches!(call.invocant, Expr::BareWord(word) if word == "self");
                    if !self.captured_only {
                        self.written.insert(format!(".{method}()"));
                    }
                }
            }
            Expr::AssignExpr {
                name,
                expr,
                is_bind: true,
            } => self.alias(name, expr),
            _ => {}
        }
        walk_expr(self, expr);
    }

    fn visit_param(&mut self, param: &'ast ParamDef) {
        self.declared.insert(param.name.clone());
        // `-> (:$key, :$value! is raw) { $value = 1 }`
        self.pair_values |= param.named
            && param.name == "value"
            && param.traits.iter().any(|t| t == "rw" || t == "raw");
        walk_param(self, param);
    }

    fn visit_name(&mut self, name: &str, kind: NameKind) {
        match kind {
            NameKind::AssignTarget if !self.captured_only => {
                self.written.insert(name.to_string());
            }
            NameKind::VarDecl | NameKind::Param | NameKind::BlockParam => {
                self.declared.insert(name.to_string());
            }
            _ => {}
        }
    }
}

/// Whether `expr` is `Type.new(...)` over plain variables other than `self`: a
/// constructor of another object, which has no way to write an attribute of
/// this one.
// Cost: O(a), a = arguments.
fn constructs_from_variables(expr: &Expr) -> bool {
    matches!(expr, Expr::MethodCall { target, name, args, .. }
        if *name == crate::sym!("new")
            && matches!(target.as_ref(), Expr::BareWord(class) if class != "self")
            && args.iter().all(Compiler::cannot_write_variables))
}

/// Whether the text of one of `exprs` writes the variable `key`.
// Cost: O(n), n = size of `exprs`.
fn writes_directly(key: &str, exprs: &[&Expr]) -> bool {
    let mut scan = WriteScan::default();
    for expr in exprs {
        if !Compiler::cannot_write_variables(expr) {
            scan.visit_expr(expr);
        }
    }
    scan.written.contains(key)
}

/// Whether the callable `body` writes the variable, element or attribute that
/// `read` names. For the topic itself, which stands for any of them, whether it
/// writes one at all.
// Cost: O(n), n = size of `body`.
pub(super) fn writes_container_of(read: &Expr, body: &Expr) -> bool {
    let mut read = read.peel_parens();
    while let Expr::Index { target, .. } = read {
        read = target.peel_parens();
    }
    let Some(key) = operand_key(read).or_else(|| accessor_key(read)) else {
        return false;
    };
    if Compiler::cannot_write_variables(body) {
        return false;
    }
    let mut scan = WriteScan::default();
    scan.visit_expr(body);
    match key.as_str() {
        "_" => !scan.written.is_empty(),
        key => scan.written.contains(key),
    }
}

/// Whether an operand of `operands` reads a scalar that the text of a later
/// one writes. TRIR reads each operand where it stands, so it leaves such a
/// body to the bytecode compiler.
// Cost: O(1) when only the first operand can write a variable, else O(o * n),
// o = operands, n = size of their trees.
pub(crate) fn has_late_write(operands: &[&Expr]) -> bool {
    let Some(last_writer) = operands
        .iter()
        .rposition(|operand| !Compiler::cannot_write_variables(operand))
    else {
        return false;
    };
    (0..last_writer).any(|i| {
        let mut operand = operands[i].peel_parens();
        while let Expr::Index { target, .. }
        | Expr::IndexAssign { target, .. }
        | Expr::CompoundAssign { target, .. } = operand
        {
            operand = target.peel_parens();
        }
        operand_key(operand)
            .or_else(|| accessor_key(operand))
            .is_some_and(|key| writes_directly(&key, &operands[i + 1..=last_writer]))
    })
}

/// What the compiler asks about the scalars of a unit.
#[derive(Default)]
pub(super) struct UnitWrites {
    /// The variables the routines and closures write without declaring them,
    /// and those that share a container with another variable.
    pub(super) captured: HashSet<String>,
    /// The scalars declared with a `:=`: one may stand for an Array or a Hash.
    pub(super) bound: HashSet<String>,
    /// Whether the unit writes the `.value` of a Pair somewhere.
    pub(super) pair_values: bool,
    /// The public scalar attributes the unit declares: whether one of the name
    /// is `is rw`, and whether one is not.
    attributes: HashMap<String, (bool, bool)>,
    /// The names of the methods the unit declares.
    methods: HashSet<String>,
    /// Whether the unit augments a class.
    augments: bool,
    /// As in [`WriteScan`].
    class_rw: HashMap<String, HashSet<String>>,
    /// Whether the unit declares a method `map`, which a `for` over an object
    /// of that class may have to call (`for_own_map`).
    pub(super) own_map: bool,
    /// The core routines a sub of an inner scope of the unit is named like. A
    /// call outside of that scope means the core one, also while the scope
    /// runs (#25877).
    pub(super) hidden_core: HashSet<Symbol>,
    /// The routines of the unit that a routine of a scope further in hides
    /// (`block_lexsubs.rs`, #26024).
    pub(super) hidden_routines: Vec<Symbol>,
    /// Those of `hidden_routines` that one in a routine or a closure hides.
    pub(super) hidden_in_routines: Vec<Symbol>,
}

/// Whether `name` is a core routine that a call may reach through its value
/// (`&CORE::uc`): one that leaves a frame of its caller has to run in it.
// Cost: O(l), l = length of the name.
fn is_hideable_core_routine(name: &str) -> bool {
    crate::builtin_functions::is_builtin_function(name)
        && !matches!(
            name,
            "die"
                | "fail"
                | "succeed"
                | "proceed"
                | "next"
                | "last"
                | "redo"
                | "warn"
                | "sink"
                | "quietly"
                | "exit"
                | "RUN-MAIN"
        )
}

/// The [`UnitWrites`] of `body`.
// Cost: O(n * d), n = size of the tree, d = nesting depth of its callables.
pub(super) fn unit_writes(body: &[Stmt]) -> UnitWrites {
    let mut scan = WriteScan {
        captured_only: true,
        ..Default::default()
    };
    for stmt in body {
        scan.visit_stmt(stmt);
    }
    scan.written.extend(scan.aliased);
    // A routine of the unit itself is the meaning of its name everywhere.
    for stmt in body {
        if let Stmt::SubDecl { name, .. } = stmt {
            scan.core_named.remove(name);
        }
    }
    let (hidden_routines, hidden_in_routines) = super::block_lexsubs::hidden_routines(body);
    UnitWrites {
        hidden_core: scan.core_named,
        hidden_routines,
        hidden_in_routines,
        captured: scan.written,
        bound: scan.bound,
        pair_values: scan.pair_values,
        own_map: scan.own_map,
        attributes: scan.attributes,
        methods: scan.methods,
        augments: scan.augments,
        class_rw: scan.class_rw,
    }
}

/// The last part of the package name `name`.
// Cost: O(l), l = length of the name.
fn last_part(name: &str) -> &str {
    name.rsplit("::").next().unwrap_or(name)
}

impl UnitWrites {
    /// Whether the unit declares a method `name`.
    // Cost: O(l), l = length of the name.
    pub(super) fn declares_method(&self, name: &str) -> bool {
        self.methods.contains(name)
    }

    /// Whether `.name` of a core list may reach a method that the unit adds
    /// to a core class (`augment class Array { method sort { ... } }`).
    // Cost: O(l), l = length of the name.
    pub(super) fn may_augment_with(&self, name: &str) -> bool {
        self.augments && self.methods.contains(name)
    }

    /// Whether every attribute `name` the unit declares is read-only, and no
    /// method has the name.
    // Cost: O(l), l = length of the name.
    pub(super) fn is_readonly_accessor(&self, name: &str) -> bool {
        self.attributes.get(name).is_some_and(|(rw, ro)| *ro && !rw) && !self.methods.contains(name)
    }

    /// Whether `$.name` in a method of `class` reads an `is rw` attribute that
    /// the class declares itself, so that a second read runs no code.
    // Cost: O(l), l = length of the names.
    pub(super) fn is_own_rw_attribute(&self, class: &str, name: &str) -> bool {
        self.class_rw
            .get(last_part(class))
            .is_some_and(|own| own.contains(name))
            && !self.methods.contains(name)
    }
}

impl Compiler {
    /// Before the operands of a call or operator are compiled: note the ones
    /// that a later operand can write but that cannot be read again after it,
    /// an accessor call or a short-circuit operator. [`Self::compile_expr`]
    /// leaves the container of such an operand on the stack. Answers their
    /// positions.
    // Cost: as `reread_late_written_operands`.
    pub(super) fn expect_late_writes(&mut self, operands: &[&Expr]) -> Vec<usize> {
        let Some(last_writer) = operands
            .iter()
            .rposition(|operand| !Self::cannot_write_variables(operand))
        else {
            return Vec::new();
        };
        let mut noted = Vec::new();
        for i in 0..last_writer {
            let later = &operands[i + 1..=last_writer];
            if self.late_read(operands[i], later).is_some()
                || self.hoist_late_operand(operands[i], later)
            {
                continue;
            }
            if self.names_late_written_container(operands[i], later) {
                self.late_cells
                    .push(std::ptr::from_ref(operands[i].peel_parens()));
                noted.push(i);
            }
        }
        noted
    }

    /// [`Self::expect_late_writes`] for a method's arguments.
    // Cost: as there.
    pub(super) fn expect_late_writes_in(&mut self, args: &[Expr]) -> Vec<usize> {
        if args.len() < 2 {
            return Vec::new();
        }
        let operands: Vec<&Expr> = args.iter().collect();
        self.expect_late_writes(&operands)
    }

    /// After the `count` elements of an array were compiled, whose slots hold
    /// values: take the values of the containers left at `noted`.
    // Cost: O(c), c = `noted`.
    pub(super) fn emit_late_values(&mut self, noted: &[usize], count: usize) {
        self.emit_late_entry_values(noted, count, 1);
    }

    /// [`Self::emit_late_values`] for `count` values that are the last of
    /// `width` stack entries each.
    // Cost: as there.
    pub(super) fn emit_late_entry_values(&mut self, noted: &[usize], count: usize, width: usize) {
        for i in noted {
            self.code
                .emit(OpCode::DecontBelow(((count - 1 - i) * width) as u32));
        }
    }

    /// Whether `operand` is an accessor call, or chooses between operands one
    /// of which is a variable or such a call, that `later` can write.
    // Cost: O(a * n), a = operands it chooses from, n = size of `later`.
    pub(super) fn names_late_written_container(&self, operand: &Expr, later: &[&Expr]) -> bool {
        let mut arms = vec![operand];
        while let Some(arm) = arms.pop() {
            let arm = arm.peel_parens();
            if let Some(choice) = Choice::of(arm) {
                arms.extend(choice.arms());
            } else if let Some(attribute) = twigil_accessor(arm).map(str::to_string).or_else(|| {
                accessor_key(arm).map(|key| key[1..].trim_end_matches("()").to_string())
            }) {
                if self.can_write(&format!(".{attribute}()"), later)
                    || self.can_write(&format!("!{attribute}"), later)
                    || self.can_write(&format!(".{attribute}"), later)
                {
                    return true;
                }
            } else if matches!(arm, Expr::Var(_))
                && !std::ptr::eq(arm, operand)
                && self.is_late_written(arm, later)
            {
                return true;
            }
        }
        false
    }

    /// Compile `expr` as [`Self::expect_late_writes`] asked, or answer `false`
    /// with nothing emitted.
    // Cost: O(p), p = pending operands, plus compiling `expr`.
    pub(super) fn compile_late_cell(&mut self, expr: &Expr) -> bool {
        if let Some(first) = self.begin_late_hoist(expr) {
            self.compile_expr(&first);
            return true;
        }
        if self.late_cells.is_empty() {
            return false;
        }
        let expr = expr.peel_parens();
        let Some(at) = self
            .late_cells
            .iter()
            .rposition(|noted| std::ptr::eq(*noted, expr))
        else {
            return false;
        };
        self.late_cells.swap_remove(at);
        self.compile_late_cell_arm(expr);
        true
    }

    // Cost: O(a), a = operands `arm` chooses from, plus compiling them.
    fn compile_late_cell_arm(&mut self, arm: &Expr) {
        let arm = arm.peel_parens();
        if self.compile_container_choice(arm, Self::compile_late_cell_arm) {
            return;
        }
        if let Some(attribute) = twigil_accessor(arm) {
            self.compile_expr(&twigil_call(attribute));
            self.mark_trailing_method_call_as_accessor_ref();
            return;
        }
        self.compile_expr(arm);
        self.emit_cell_of_arm(arm);
    }

    /// Whether printing the value of `expr` can run code of the program: a
    /// `.map` not read yet, a user `.gist` or `.Str`. Only a literal and an
    /// interpolated string are known not to.
    // Cost: O(1).
    pub(super) fn rendering_can_run_code(expr: &Expr) -> bool {
        !matches!(
            expr.peel_parens(),
            Expr::Literal(_) | Expr::StringInterpolation(_)
        )
    }

    /// Keep a plain scalar operand live across earlier writes, whether
    /// from rendering another argument or assigning a hyper element.
    // Cost: O(1).
    pub(super) fn keep_operand_cell(&mut self, expr: &Expr) {
        let arm = expr.peel_parens();
        let Expr::Var(name) = arm else {
            return;
        };
        let plain = name != "_"
            && name.starts_with(|c: char| c.is_alphabetic() || c == '_')
            && !name.contains("::");
        if !plain {
            return;
        }
        match self.local_map.get(name.as_str()) {
            Some(&slot) => {
                self.code.emit(OpCode::KeepLocalCell(slot));
            }
            None => self.emit_cell_of_arm(arm),
        }
    }

    /// Turn the value of `arm`, just compiled, into the container it names.
    // Cost: O(1).
    fn emit_cell_of_arm(&mut self, arm: &Expr) {
        match arm {
            Expr::Var(name) if !self.is_readonly_scalar_param(name) => {
                self.emit_wrap_var_ref(name);
                self.code.emit(OpCode::CaptureVarCell);
            }
            _ if Self::is_accessor_shaped_source(arm) => {
                self.mark_trailing_method_call_as_accessor_ref();
            }
            _ => {}
        }
    }

    /// After every operand of a call or operator was compiled, one stack entry
    /// each: read again the ones a later operand can write. `compile` gets the
    /// expression to read in place of operand `i` and emits it the way the
    /// operand loop emitted that operand.
    // Cost: O(1) when no operand after the first can write a variable, else
    // O(o * n), o = operands, n = size of their trees.
    pub(super) fn reread_late_written_operands(
        &mut self,
        operands: &[&Expr],
        compile: impl FnMut(&mut Self, &Expr, usize),
    ) {
        self.reread_late_written_entries(operands, 1, compile);
    }

    /// [`Self::reread_late_written_operands`] for operands that are the last of
    /// `width` stack entries each: the values of a hash's pairs.
    // Cost: as there.
    pub(super) fn reread_late_written_entries(
        &mut self,
        operands: &[&Expr],
        width: usize,
        mut compile: impl FnMut(&mut Self, &Expr, usize),
    ) {
        let Some(last_writer) = operands
            .iter()
            .rposition(|operand| !Self::cannot_write_variables(operand))
        else {
            return;
        };
        self.late_cells.retain(|noted| {
            !operands
                .iter()
                .any(|operand| std::ptr::eq(*noted, operand.peel_parens()))
        });
        for i in 0..last_writer {
            let below = ((operands.len() - i - 1) * width + 1) as u32;
            if let Some(read) = self.late_read(operands[i], &operands[i + 1..=last_writer]) {
                let skip = self.emit_element_container_test(operands[i]);
                let start = self.code.ops.len();
                compile(self, &read, i);
                self.code.mark_element_read(start);
                self.code.emit(OpCode::ReplaceBelow(below));
                if let Some(skip) = skip {
                    self.code.patch_jump(skip);
                }
            } else if let Some(hoisted) = self.take_late_hoist(operands[i]) {
                self.reread_late_hoist(&hoisted, below, |c, read| compile(c, read, i));
            }
        }
    }

    /// Jump over reading `(@a[0] = v)` again when `@a` turns out to be a native
    /// array: the assignment answered `v`, not an element's container.
    // Cost: O(d), d = subscripts of the element.
    fn emit_element_container_test(&mut self, operand: &Expr) -> Option<usize> {
        let Expr::IndexAssign { target, .. } = operand.peel_parens() else {
            return None;
        };
        let mut root = target.peel_parens();
        while let Expr::Index { target, .. } = root {
            root = target.peel_parens();
        }
        let slot = self.local_map.get(&operand_key(root)?).copied()?;
        self.code.emit(OpCode::LocalHasElementContainers(slot));
        Some(self.code.emit(OpCode::JumpIfFalse(0)))
    }

    /// [`Self::reread_late_written_operands`] for a method's arguments, and
    /// for its invocant when that is on the stack right below them. A deferred
    /// slip leaves the arguments out of stack order. `invocant` comes with the
    /// name of the method it is compiled for.
    // Cost: as there.
    pub(super) fn reread_late_written_args(
        &mut self,
        invocant: Option<(&Expr, &str)>,
        args: &[Expr],
        deferred_slips: &[bool],
    ) {
        if !deferred_slips.is_empty() {
            for arg in args {
                self.take_late_hoist(arg);
            }
            return;
        }
        // `@a[0, 1].map({ $_ = 6 })`: the stack holds the elements' containers,
        // which see every later write and must reach the method as they are.
        let invocant = invocant.filter(|(target, method)| {
            !(matches!(target.peel_parens(), Expr::Index { .. })
                && Self::method_iterates_receiver_elements(method))
        });
        let operands: Vec<&Expr> = invocant
            .iter()
            .map(|(target, _)| *target)
            .chain(args)
            .collect();
        self.reread_late_written_operands(&operands, |c, operand, i| {
            if let Some((_, method)) = invocant
                && i == 0
            {
                c.compile_expr(operand);
                c.mark_trailing_index_as_invocant_ref(
                    operand,
                    crate::compile_shared::vivifies_undefined_receiver(method),
                    false,
                    crate::compile_shared::writes_receiver_value(method),
                );
            } else {
                c.compile_method_arg(operand);
            }
        });
    }

    /// [`Self::reread_late_written_operands`] for `left OP right`.
    // Cost: as there.
    pub(super) fn reread_late_written_left(&mut self, left: &Expr, right: &Expr) {
        self.reread_late_written_operands(&[left, right], |c, left, _| c.compile_expr(left));
    }

    /// What to read once `later` ran to get the value `operand` holds then, or
    /// `None` when no operand of `later` can change it. Reading it has no side
    /// effect: an assignment is answered by its variable.
    // Cost: O(n), n = size of `later`; O(1) for an operand that has no
    // container the compiler knows.
    // ast-walkers: allow -- it peels the one node an assignment names; an unknown node has no read
    fn late_read<'e>(&self, operand: &'e Expr, later: &[&Expr]) -> Option<Cow<'e, Expr>> {
        let operand = operand.peel_parens();
        if twigil_accessor(operand).is_some() {
            return None;
        }
        match operand {
            Expr::AssignExpr { name, .. } if !name.starts_with(['@', '%', '&', '\\']) => self
                .can_write(name, later)
                .then(|| Cow::Owned(Expr::Var(name.clone()))),
            // `(a = 5)` and `(a += 1)` answer what `\\a` was bound to.
            Expr::AssignExpr { name, .. } if name.starts_with('\\') => self
                .late_read(&Expr::BareWord(name[1..].to_string()), later)
                .map(|read| Cow::Owned(read.into_owned())),
            Expr::CompoundAssign { target, .. } => {
                let target = target.peel_parens();
                match target {
                    Expr::BareWord(_) => self.late_read(target, later),
                    // `(my int $x) += 1` answers the number, not a container.
                    Expr::Var(name)
                        if self
                            .local_types
                            .get(name)
                            .is_some_and(|ty| self.is_native_type_constraint(ty)) =>
                    {
                        None
                    }
                    Expr::Var(_) | Expr::Index { .. } => self
                        .is_late_written(target, later)
                        .then_some(Cow::Borrowed(target)),
                    _ => None,
                }
            }
            // `(@a[0] = 3)` answers the element.
            Expr::IndexAssign {
                target,
                index,
                is_positional,
                ..
            } => {
                let element = Expr::Index {
                    target: target.clone(),
                    index: index.clone(),
                    is_positional: *is_positional,
                    spelling: Default::default(),
                };
                self.is_late_written(&element, later)
                    .then_some(Cow::Owned(element))
            }
            Expr::Itemize(item)
            | Expr::Contextualizer {
                kind: crate::ast::ContextKind::Item,
                inner: item,
            } => (matches!(item.peel_parens(), Expr::Var(_)) && self.is_late_written(item, later))
                .then_some(Cow::Borrowed(operand)),
            Expr::MethodCall {
                target, name, args, ..
            } if *name == crate::sym!("item") && args.is_empty() => {
                (matches!(target.peel_parens(), Expr::Var(_) | Expr::Index { .. })
                    && self.is_late_written(target, later))
                .then_some(Cow::Borrowed(operand))
            }
            // The same branch is taken again: nothing writes the condition.
            Expr::Ternary {
                cond,
                then_expr,
                else_expr,
            } => {
                let arms = [then_expr.as_ref(), else_expr.as_ref()];
                (Self::cannot_write_variables(cond)
                    && !self.is_late_written(cond, later)
                    && arms.iter().all(|arm| Self::cannot_write_variables(arm))
                    && arms.iter().any(|arm| self.is_late_written(arm, later)))
                .then_some(Cow::Borrowed(operand))
            }
            // `do { $x }` and `(my $y := $x)` answer the variable.
            Expr::DoBlock {
                body, label: None, ..
            } => match Self::only_statement(body) {
                Some(Stmt::Expr(read))
                    if matches!(read.peel_parens(), Expr::Var(_))
                        && self.is_late_written(read, later) =>
                {
                    Some(Cow::Borrowed(read))
                }
                _ => None,
            },
            Expr::DoStmt(stmt) => {
                if let Some(name) = self.scalar_decl_container_name(operand) {
                    return self
                        .can_write(name, later)
                        .then(|| Cow::Owned(Expr::Var(name.to_string())));
                }
                let declared = match stmt.as_ref() {
                    Stmt::BindGroup(stmts) => Self::only_statement(stmts),
                    stmt => Some(stmt),
                };
                match declared {
                    Some(Stmt::VarDecl {
                        name,
                        bind: Some(_),
                        ..
                    }) if !name.starts_with(['@', '%', '&', '\\'])
                        && self.can_write(name, later) =>
                    {
                        Some(Cow::Owned(Expr::Var(name.clone())))
                    }
                    _ => None,
                }
            }
            // A sigilless name reads what it was bound to.
            Expr::BareWord(_) => (self.sigilless_local_container_name(operand).is_some()
                && later.iter().any(|expr| !Self::cannot_write_variables(expr)))
            .then_some(Cow::Borrowed(operand)),
            _ => self
                .is_late_written(operand, later)
                .then_some(Cow::Borrowed(operand)),
        }
    }

    /// The one statement of `body` that is no line mark.
    // Cost: O(s), s = statements of `body`.
    fn only_statement(body: &[Stmt]) -> Option<&Stmt> {
        let mut stmts = body
            .iter()
            .filter(|stmt| !matches!(stmt, Stmt::SetLine(..)));
        stmts.next().filter(|_| stmts.next().is_none())
    }

    /// Whether evaluating `later` can change what the operand `operand` reads,
    /// so that reading it again answers what its container holds.
    // Cost: O(n), n = size of `later`, for a variable or an element with a
    // plain subscript; O(1) for anything else.
    pub(super) fn is_late_written(&self, operand: &Expr, later: &[&Expr]) -> bool {
        let operand = operand.peel_parens();
        // A bare array or hash is passed as itself.
        if matches!(operand, Expr::ArrayVar(_) | Expr::HashVar(_)) {
            return false;
        }
        if twigil_accessor(operand).is_some() {
            return false;
        }
        // `@a[0] += v` reads the element.
        let mut variable = Self::peel_assign_identity(operand);
        while let Expr::Index { target, index, .. } = variable {
            // The element is the one the subscripts named when it was reached.
            if !self.subscript_stays(index, later) {
                return false;
            }
            variable = target.peel_parens();
            // `$.a[0]` calls the accessor once: `hoist_late_operand`.
            if twigil_accessor(variable).is_some() {
                return false;
            }
        }
        // The container a call returned: any code may write it.
        if let Expr::Var(name) = Self::peel_assign_identity(variable)
            && crate::ast::call_result::is_call_result_name(name)
        {
            return later.iter().any(|expr| !Self::cannot_write_variables(expr));
        }
        !self.is_readonly_param_operand(operand)
            && operand_key(variable).is_some_and(|key| {
                self.can_write(&key, later)
                    // `$.v` reads what `$!v = 7` writes.
                    || key
                        .strip_prefix('.')
                        .is_some_and(|name| self.can_write(&format!("!{name}"), later))
            })
    }

    /// The variable read by the left side of `$x OP= v`.
    // Cost: O(1).
    fn peel_assign_identity(expr: &Expr) -> &Expr {
        match expr {
            Expr::Unary {
                op: TokenKind::MetaAssignIdentity(_),
                expr,
                ..
            } => expr.as_ref(),
            _ => expr,
        }
    }

    /// Whether the subscript `index` can be evaluated again after `later` to
    /// the same keys: plain values, a list of them, or an operator over two.
    // Cost: O(k * n), k = parts of the subscript, n = size of `later`.
    pub(super) fn subscript_stays(&self, index: &Expr, later: &[&Expr]) -> bool {
        let stays = |part: &Expr| {
            Self::cannot_write_variables(part)
                && !operand_key(part).is_some_and(|key| self.can_write(&key, later))
        };
        match index.peel_parens() {
            Expr::ArrayLiteral(parts) => parts.iter().all(stays),
            Expr::Binary { left, right, .. } => stays(left) && stays(right),
            part => stays(part),
        }
    }

    /// Whether evaluating the subscript `index` after `value` instead of before
    /// it gives the same key and runs no code.
    // Cost: O(k * n), k = nodes of `index`, n = size of `value`.
    pub(super) fn subscript_keeps(&self, index: &Expr, value: &Expr) -> bool {
        let mut pending = vec![index];
        while let Some(part) = pending.pop() {
            match part.peel_parens() {
                Expr::ArrayLiteral(parts) => pending.extend(parts),
                Expr::Binary { left, right, .. } => pending.extend([&**left, &**right]),
                Expr::Whatever => {}
                part if self.subscript_stays(part, &[value]) => {}
                _ => return false,
            }
        }
        true
    }

    /// Whether a routine or a block of the unit writes the array or the hash
    /// `expr` names, which it does not declare itself.
    // Cost: O(|name|).
    pub(super) fn is_written_by_callable(&self, expr: &Expr) -> bool {
        matches!(expr, Expr::ArrayVar(_) | Expr::HashVar(_))
            && operand_key(expr).is_some_and(|key| self.unit_writes.captured.contains(&key))
    }

    /// Whether evaluating `later` can write the variable `key`.
    // Cost: O(n), n = size of `later`.
    fn can_write(&self, key: &str, later: &[&Expr]) -> bool {
        // What a closure writes to its own topic says nothing about this one.
        writes_directly(key, later)
            || (key != "_"
                && self.unit_writes.captured.contains(key)
                && later.iter().any(|operand| {
                    !Self::cannot_write_variables(operand)
                        && !(key.starts_with(['!', '.']) && constructs_from_variables(operand))
                }))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn captured(src: &str) -> Vec<String> {
        let (stmts, _) = crate::parse_dispatch::parse_source(src).expect("parses");
        let mut names: Vec<_> = unit_writes(&stmts).captured.into_iter().collect();
        names.sort();
        names
    }

    #[test]
    fn a_routine_that_writes_an_outer_variable_counts() {
        assert_eq!(captured("my $n; sub f { $n = 5 }"), ["n"]);
        assert_eq!(captured("my $n; my &c = { $n++ }"), ["n"]);
        assert_eq!(captured("my $n; my &c = { $n += 2 }"), ["n"]);
        assert_eq!(captured("my $n; sub f($m) { $n += $m }"), ["n"]);
        assert_eq!(captured("my @a; sub f { @a[0] = 5 }"), ["@a"]);
        assert_eq!(
            captured("class C { has $!v; method m { $!v = 1 } }"),
            ["!v"]
        );
    }

    #[test]
    fn a_shared_container_counts() {
        assert_eq!(captured("my $x; my $y := $x;"), ["x", "y"]);
        assert_eq!(captured("sub f { my $x; my $y; $y := $x }"), ["x", "y"]);
        assert!(captured("my $y := 5;").is_empty());
    }

    #[test]
    fn a_write_outside_a_callable_or_to_its_own_variable_does_not() {
        assert!(captured("my $n; $n = 5; $n++").is_empty());
        assert!(captured("sub f { my $n; $n = 5; $n++ }").is_empty());
        assert!(captured("sub f($n is copy) { $n++ }").is_empty());
    }
}
