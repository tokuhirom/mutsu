//! Operands below a call that a later operand writes (#23342).
//!
//! `f($c.v[0], ($c.v[0] = 7))` hands `f` the element's container in rakudo, so
//! the store shows. Reading `$c.v[0]` again would call the accessor twice.
//! The compiler binds what the call returned to a temporary instead
//! (`mutsu_syntax::ast::call_result`), and reads the operand below that
//! temporary both times.

use std::borrow::Cow;

use super::Compiler;
use super::late_writes::{accessor_key, twigil_accessor, twigil_call};
use crate::ast::{Expr, Stmt, call_result};
use crate::lvalue_call::{LvalueCall, classify};
use crate::opcode::OpCode;

/// The element `operand`, with `self.a` for the `$.a` it is an element of.
// Cost: O(d), d = subscripts; O(m) for an element of a `$.a`, m = its size.
fn called_root(operand: &Expr) -> Cow<'_, Expr> {
    let mut root = operand;
    while let Expr::Index { target, .. } = root {
        root = target.as_ref();
    }
    let Some(call) = twigil_accessor(root).map(twigil_call) else {
        return Cow::Borrowed(operand);
    };
    let mut element = operand.clone();
    let mut root = &mut element;
    while let Expr::Index { target, .. } = root {
        root = target.as_mut();
    }
    *root = call;
    Cow::Owned(element)
}

/// An operand rewritten to read below a temporary.
#[derive(Clone)]
pub(super) struct HoistedOperand {
    /// The operand the source has.
    at: *const Expr,
    /// The declarations of the temporaries.
    setup: Vec<Stmt>,
    /// What is compiled in the operand's place.
    first: Expr,
    /// What reads the container again, without side effects.
    pub(super) read: Expr,
    /// The temporary, when `read` answers what was assigned only if the call
    /// returned a container.
    needs_container: Option<String>,
}

impl Compiler {
    /// Whether `later` can write what the call at the root of `operand`
    /// answers. The operand is then compiled as the [`HoistedOperand`] noted.
    // Cost: O(n + m), n = size of `later`, m = size of `operand`, which is
    // copied when it qualifies.
    pub(super) fn hoist_late_operand(&mut self, operand: &Expr, later: &[&Expr]) -> bool {
        let operand = operand.peel_parens();
        let Some(mut hoisted) = self.hoisted_below_call(operand, later) else {
            return false;
        };
        hoisted.at = std::ptr::from_ref(operand);
        self.late_hoists.push(hoisted);
        true
    }

    /// Before the receiver of a call of `method` is compiled: note the accessor
    /// call `$c.v`, or an element of one, that an argument can write. The
    /// method gets what the container of an `is rw` attribute holds after the
    /// arguments.
    // Cost: O(1) for a receiver of another shape, else O(a * n), a = `args`,
    // n = their size.
    pub(super) fn hoist_late_receiver(&mut self, target: &Expr, method: &str, args: &[Expr]) {
        let receiver = target.peel_parens();
        let element = matches!(receiver, Expr::Index { .. });
        let twigil = twigil_accessor(receiver);
        // These compile an element as a location of their own.
        let takes_location = Self::method_iterates_receiver_elements(method)
            || crate::compile_shared::vivifies_undefined_receiver(method)
            || crate::compile_shared::writes_receiver_value(method);
        if element && takes_location
            || !element && twigil.is_none() && accessor_key(receiver).is_none()
        {
            return;
        }
        let later: Vec<&Expr> = args.iter().collect();
        if later.iter().all(|arg| Self::cannot_write_variables(arg)) {
            return;
        }
        if element {
            // The element's container is found before the arguments run, and
            // read after them.
            if self.hoisted_below_call(receiver, &later).is_some() {
                let (setup, held) =
                    call_result::bind_call_result(called_root(receiver).into_owned());
                self.late_hoists.push(HoistedOperand {
                    at: std::ptr::from_ref(receiver),
                    setup: vec![setup],
                    first: held.clone(),
                    read: held,
                    needs_container: None,
                });
            }
            return;
        }
        if !self.names_late_written_container(receiver, &later) {
            return;
        }
        let key = accessor_key(receiver);
        let name = twigil.or_else(|| key.as_ref().map(|key| key[1..].trim_end_matches("()")));
        if name.is_some_and(|name| self.unit_writes.is_readonly_accessor(name)) {
            return;
        }
        let own = twigil.is_some_and(|name| {
            self.unit_writes
                .is_own_rw_attribute(self.runtime_current_package(), name)
        });
        let (setup, read) = if own {
            (Vec::new(), receiver.clone())
        } else {
            let call = twigil.map_or_else(|| receiver.clone(), twigil_call);
            let (setup, held) = call_result::bind_call_result(call);
            (vec![setup], held)
        };
        self.late_hoists.push(HoistedOperand {
            at: std::ptr::from_ref(receiver),
            setup,
            first: read.clone(),
            read,
            needs_container: None,
        });
    }

    // Cost: as `hoist_late_operand`.
    // ast-walkers: allow -- it rewrites the operand's own spine (`.item` over a
    // call or a subscript); what stands beside the spine is not its concern.
    fn hoisted_below_call(&self, operand: &Expr, later: &[&Expr]) -> Option<HoistedOperand> {
        let plain = |setup: Vec<Stmt>, element: Expr| HoistedOperand {
            at: std::ptr::null(),
            setup,
            first: element.clone(),
            read: element,
            needs_container: None,
        };
        match operand {
            Expr::Index { .. } => {
                let operand = called_root(operand);
                let operand = operand.as_ref();
                let mut root = operand;
                while let Expr::Index { target, index, .. } = root {
                    if !self.subscript_stays(index, later) {
                        return None;
                    }
                    root = target.as_ref();
                }
                if accessor_key(root).is_none() || !self.names_late_written_container(root, later) {
                    return None;
                }
                let (setup, element) = call_result::hoist_call_root(operand.clone()).ok()?;
                Some(plain(vec![setup], element))
            }
            // `$c.v.item`
            Expr::MethodCall {
                target, name, args, ..
            } if *name == crate::sym!("item") && args.is_empty() => {
                let below = target.peel_parens();
                let (setup, held) = if accessor_key(below).is_some() {
                    if !self.names_late_written_container(below, later) {
                        return None;
                    }
                    let (setup, held) = call_result::bind_call_result(below.clone());
                    (vec![setup], held)
                } else {
                    let hoisted = self.hoisted_below_call(below, later)?;
                    (hoisted.setup, hoisted.read)
                };
                let mut item = operand.clone();
                if let Expr::MethodCall { target, .. } = &mut item {
                    **target = held;
                }
                Some(plain(setup, item))
            }
            // `($c.v = 3)` answers the container it wrote.
            Expr::LvalueCall { form, args } => {
                let Some(LvalueCall::AssignMethod(call)) = classify(form.name(), args) else {
                    return None;
                };
                let Expr::Literal(method) = call.method else {
                    return None;
                };
                let without_args = matches!(call.method_args, Expr::ArrayLiteral(args) | Expr::BracketArray(args, _) if args.is_empty());
                if !without_args {
                    return None;
                }
                let accessor = Expr::MethodCall {
                    target: Box::new(call.invocant.clone()),
                    name: crate::symbol::Symbol::intern(method.as_str()?),
                    args: Vec::new(),
                    modifier: None,
                    quoted: false,
                    sugar: false,
                };
                if !self.names_late_written_container(&accessor, later) {
                    return None;
                }
                let (setup, held) = call_result::bind_call(accessor);
                let Expr::Var(name) = &held else {
                    return None;
                };
                Some(HoistedOperand {
                    at: std::ptr::null(),
                    setup,
                    first: Expr::AssignExpr {
                        name: name.clone(),
                        expr: Box::new(call.value.clone()),
                        is_bind: false,
                    },
                    needs_container: Some(name.clone()),
                    read: held,
                })
            }
            _ => None,
        }
    }

    /// The variable that holds the left side of `left ~~ right` when `right`
    /// writes it: rakudo matches against what the container holds then. An
    /// element or an accessor's container is bound to a temporary here.
    // Cost: O(n), n = size of `right`.
    pub(super) fn late_written_match_lhs(&mut self, left: &Expr, right: &Expr) -> Option<Expr> {
        // A block or a regex runs once the match reads its left side.
        if Self::cannot_write_variables(right)
            || matches!(
                right.peel_parens(),
                Expr::Block(_)
                    | Expr::AnonSub { .. }
                    | Expr::AnonSubParams { .. }
                    | Expr::Lambda { .. }
            )
        {
            return None;
        }
        let left = left.peel_parens();
        match left {
            Expr::Var(name) if twigil_accessor(left).is_none() => {
                (name != "_" && self.is_late_written(left, &[right])).then(|| left.clone())
            }
            Expr::Index { .. } if self.is_late_written(left, &[right]) => {
                let (setup, held) = call_result::bind_call_result(left.clone());
                self.compile_stmt(&setup);
                Some(held)
            }
            _ if (accessor_key(left).is_some() || twigil_accessor(left).is_some())
                && self.names_late_written_container(left, &[right]) =>
            {
                let (setup, held) = call_result::bind_call_result(left.clone());
                self.compile_stmt(&setup);
                Some(held)
            }
            _ => None,
        }
    }

    /// Declare the temporary of the operand `expr` when
    /// [`Self::hoist_late_operand`] noted it, and answer what is compiled in
    /// its place.
    // Cost: O(1) when nothing is noted, else O(p) plus copying the operand,
    // p = pending operands.
    pub(super) fn begin_late_hoist(&mut self, expr: &Expr) -> Option<Expr> {
        if self.late_hoists.is_empty() {
            return None;
        }
        let expr = std::ptr::from_ref(expr.peel_parens());
        let hoisted = self
            .late_hoists
            .iter()
            .rfind(|hoisted| std::ptr::eq(hoisted.at, expr))?;
        let (setup, first) = (hoisted.setup.clone(), hoisted.first.clone());
        for stmt in &setup {
            self.compile_stmt(stmt);
        }
        Some(first)
    }

    /// The operand noted for `operand`, which is forgotten.
    // Cost: O(p), p = pending operands.
    pub(super) fn take_late_hoist(&mut self, operand: &Expr) -> Option<HoistedOperand> {
        let operand = std::ptr::from_ref(operand.peel_parens());
        let at = self
            .late_hoists
            .iter()
            .rposition(|hoisted| std::ptr::eq(hoisted.at, operand))?;
        Some(self.late_hoists.swap_remove(at))
    }

    /// Note the elements `f($c) = 3` of a list literal that a later element
    /// writes. The list holds the container of any other element.
    // Cost: O(e) without such an assignment, else O(e * n), e = elements,
    // n = size of the list.
    pub(super) fn hoist_assigned_elements(&mut self, elems: &[Expr]) -> bool {
        let mut noted = false;
        for (i, elem) in elems.iter().enumerate() {
            // The list holds the container that `$c.v = 3` stored into.
            if matches!(elem.peel_parens(), Expr::LvalueCall { .. })
                && !Self::assigns_through_accessor(elem)
            {
                let later: Vec<&Expr> = elems[i + 1..].iter().collect();
                noted |= !later.is_empty() && self.hoist_late_operand(elem, &later);
            }
        }
        noted
    }

    /// After every element of the list was compiled, one stack entry each:
    /// read the ones [`Self::hoist_assigned_elements`] noted.
    // Cost: O(e), e = elements.
    pub(super) fn reread_assigned_elements(&mut self, elems: &[Expr]) {
        for (i, elem) in elems.iter().enumerate() {
            if let Some(hoisted) = self.take_late_hoist(elem) {
                let below = (elems.len() - i) as u32;
                self.reread_late_hoist(&hoisted, below, |c, read| c.compile_expr(read));
            }
        }
    }

    /// Replace the stack entry `below` the top by what `hoisted` holds now.
    // Cost: O(1) besides `compile`.
    pub(super) fn reread_late_hoist(
        &mut self,
        hoisted: &HoistedOperand,
        below: u32,
        compile: impl FnOnce(&mut Self, &Expr),
    ) {
        let skip = hoisted
            .needs_container
            .as_ref()
            .and_then(|name| self.local_map.get(name).copied())
            .map(|slot| {
                self.code.emit(OpCode::LocalHoldsContainer(slot));
                self.code.emit(OpCode::JumpIfFalse(0))
            });
        let start = self.code.ops.len();
        compile(self, &hoisted.read);
        self.code.mark_element_read(start);
        self.code.emit(OpCode::ReplaceBelow(below));
        if let Some(skip) = skip {
            self.code.patch_jump(skip);
        }
    }
}
