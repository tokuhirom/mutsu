//! A topicalizer over a short-circuit choice (`given $a // 2`, `$a || $b`,
//! `$a && $b`, `$c ?? $a !! $b`).
//!
//! rakudo's `//`, `||`, `&&`, their word forms and `?? !!` return the operand
//! they chose, container and all, so `given $a // 2 { $_ = 5 }` writes `$a`
//! when `$a` was chosen and dies (the topic is a read-only value) when `2`
//! was. Which operand wins is known only at run time, so the topic is compiled
//! branch by branch: each branch that leaves a plain scalar variable tags it
//! as the topic's source (`OpCode::TagContainerRef`), and a branch that leaves
//! any other value clears the tag (`OpCode::ClearContainerRefTag`). The
//! `Given` op then aliases the tagged variable, or treats the untagged topic as
//! read-only (#20102).

use super::*;

/// The operands of a choice topic, as `(test, chosen-if-test-wins,
/// chosen-otherwise)` jump shapes.
enum Choice<'a> {
    /// `left // right`, `left || right`, `left or right`: the left operand
    /// is the result when its test passes, else the right one.
    LeftIfTest {
        left: &'a Expr,
        right: &'a Expr,
        defined_test: bool,
    },
    /// `left && right`, `left and right`: the left operand is the result when
    /// it is false, else the right one.
    LeftIfFalse { left: &'a Expr, right: &'a Expr },
    /// `cond ?? then !! else`.
    Ternary {
        cond: &'a Expr,
        then_expr: &'a Expr,
        else_expr: &'a Expr,
    },
}

/// `expr` without its grouping parentheses.
// Cost: O(d), d = the grouping depth.
pub(super) fn peel_grouped(mut expr: &Expr) -> &Expr {
    while let Expr::Grouped(inner) = expr {
        expr = inner;
    }
    expr
}

impl Compiler {
    /// The plain scalar variable a choice operand leaves, which the topic may
    /// alias: a `$x` lexical (not an attribute, a dynamic, a compile-time or a
    /// `with` temp), or the scalar a declaration (`my $e = 3`) or a plain
    /// assignment (`$e = 3`) evaluates to, parenthesized or not.
    // Cost: O(d + |name|), d = the operand's grouping depth.
    fn choice_operand_source(mut expr: &Expr) -> Option<&str> {
        while let Expr::Grouped(inner) = expr {
            expr = inner;
        }
        let name = match expr {
            Expr::Var(name) => name,
            Expr::AssignExpr {
                name,
                is_bind: false,
                ..
            } => name,
            Expr::DoStmt(stmt) => match stmt.as_ref() {
                Stmt::VarDecl {
                    name,
                    anonymous: false,
                    bind: None,
                    constant: None,
                    ..
                } => name,
                _ => return None,
            },
            _ => return None,
        };
        (!name.is_empty()
            && name != "_"
            && !name.starts_with(['@', '%', '&', '!', '.', '*', '?', '^', '=', '\\'])
            && !name.contains("::")
            && !crate::with_desugar::is_tmp_name(name))
        .then_some(name.as_str())
    }

    /// The bare name of the scalar attribute a choice operand reads (`$!a //
    /// 2`): the topic is the attribute's own container.
    // Cost: O(d + |name|), d = the operand's grouping depth.
    fn choice_operand_attribute(operand: &Expr) -> Option<(&str, String)> {
        match operand.peel_parens() {
            Expr::Var(name) => Some((name, Self::rw_tail_attribute_name(name)?)),
            _ => None,
        }
    }

    /// The choice `topic` makes, peeled of grouping parentheses, when at least
    /// one of the operands it can return is a plain scalar variable.
    // Cost: O(d), d = the topic's grouping depth.
    fn topic_choice(mut topic: &Expr) -> Option<Choice<'_>> {
        while let Expr::Grouped(inner) = topic {
            topic = inner;
        }
        let choice = match topic {
            Expr::Binary {
                left, op, right, ..
            } => match op {
                TokenKind::SlashSlash => Choice::LeftIfTest {
                    left,
                    right,
                    defined_test: true,
                },
                TokenKind::OrOr | TokenKind::OrWord => Choice::LeftIfTest {
                    left,
                    right,
                    defined_test: false,
                },
                TokenKind::AndAnd | TokenKind::AndWord => Choice::LeftIfFalse { left, right },
                _ => return None,
            },
            Expr::Ternary {
                cond,
                then_expr,
                else_expr,
            } => Choice::Ternary {
                cond,
                then_expr,
                else_expr,
            },
            _ => return None,
        };
        let (a, b) = match &choice {
            Choice::LeftIfTest { left, right, .. } | Choice::LeftIfFalse { left, right } => {
                (*left, *right)
            }
            Choice::Ternary {
                then_expr,
                else_expr,
                ..
            } => (*then_expr, *else_expr),
        };
        let aliased = |operand: &Expr| {
            Self::choice_operand_source(operand).is_some()
                || Self::choice_operand_attribute(operand).is_some()
                || matches!(
                    operand.peel_parens(),
                    Expr::Index { .. } | Expr::MultiDimIndex { .. } | Expr::Ternary { .. }
                )
        };
        (aliased(a) || aliased(b)).then_some(choice)
    }

    /// Whether `topic` is a choice whose winning operand may be a variable
    /// the topic aliases (see the module doc).
    // Cost: O(d), d = the topic's grouping depth.
    pub(super) fn is_choice_topic(topic: &Expr) -> bool {
        Self::topic_choice(topic).is_some()
    }

    /// Whether an operand the `for` source or list item `expr` may answer has
    /// provably no container (`$k // 3`), so an `is rw` parameter refuses it.
    // Cost: O(a), a = operands of the choice.
    pub(super) fn choice_has_bare_operand(expr: &Expr) -> bool {
        let mut pending = Vec::new();
        pending.extend(super::container_choice::Choice::of(expr));
        while let Some(choice) = pending.pop() {
            for arm in choice.arms() {
                match super::container_choice::Choice::of(arm) {
                    Some(nested) => pending.push(nested),
                    None if matches!(arm.peel_parens(), Expr::Literal(_)) => return true,
                    None => {}
                }
            }
        }
        false
    }

    /// Tag (or clear the tag for) the operand a choice branch just left on
    /// the stack.
    // Cost: O(|name|).
    fn emit_choice_branch_tag(&mut self, operand: &Expr, as_item: bool) {
        let source = Self::choice_operand_source(operand);
        if as_item {
            // A `for` source: a scalar is the loop's one item, as `for $c`
            // iterates `$c` once whatever it holds; an array, a list or a
            // call's result is iterated.
            if source.is_some() || matches!(operand.peel_parens(), Expr::Var(_)) {
                self.code.emit(OpCode::Itemize);
                self.code.emit(OpCode::MakeArrayOfRefs(1));
            } else if let Some(name) = Self::for_iterable_source_name(operand.peel_parens()) {
                let slot = self.local_map.get(name.as_str()).copied();
                let name_idx = self.code.add_constant(Value::str(name));
                self.code.emit(OpCode::TagContainerRef(name_idx, slot));
                return;
            }
        }
        if !as_item && let Some((name, attr)) = Self::choice_operand_attribute(operand) {
            let attr_idx = self.code.add_constant(Value::str(attr));
            self.code.emit(OpCode::AttrContainerRef(attr_idx));
            let name_idx = self.code.add_constant(Value::str(name.to_string()));
            let slot = self.local_map.get(name).copied();
            self.code.emit(OpCode::TagContainerRef(name_idx, slot));
            return;
        }
        match source {
            Some(name) => {
                let slot = self.local_map.get(name).copied();
                let name_idx = self.code.add_constant(Value::str(name.to_string()));
                self.code.emit(OpCode::TagContainerRef(name_idx, slot));
            }
            None => {
                self.code.emit(OpCode::ClearContainerRefTag);
            }
        }
    }

    /// Compile a choice topic (`Self::is_choice_topic`), leaving the chosen
    /// operand's value on the stack and the topic-source tag naming it when it
    /// is a variable.
    // Cost: O(n), n = AST nodes of the topic.
    pub(super) fn compile_choice_topic(&mut self, topic: &Expr) {
        self.compile_choice_topic_as(topic, false);
    }

    /// [`Self::compile_choice_topic`] for a `for` source: the chosen operand
    /// is wrapped as the loop's single item.
    // Cost: O(n), n = AST nodes of the topic.
    pub(super) fn compile_choice_topic_items(&mut self, topic: &Expr) {
        self.compile_choice_topic_as(topic, true);
    }

    /// Compile an operand the choice may return, tagged as what the topic
    /// aliases: a variable, an element, or what a nested choice picks.
    // Cost: O(n), n = AST nodes of the operand.
    pub(super) fn compile_choice_operand(&mut self, operand: &Expr, as_item: bool) {
        if let Some(source) = self
            .symbolic_container_source(operand)
            .or_else(|| self.assigned_element_source(operand))
        {
            self.compile_choice_operand(&source, as_item);
        } else if Self::is_choice_topic(operand) {
            self.compile_choice_topic_as(operand, as_item);
        } else if self.is_element_loop_source(operand.peel_parens()) {
            let element = operand.peel_parens();
            if as_item {
                self.compile_element_loop_source(element);
            } else {
                self.compile_element_reference(element);
            }
            self.code.emit(OpCode::ClearContainerRefTag);
        } else {
            self.compile_expr(operand);
            self.emit_choice_branch_tag(operand, as_item);
        }
    }

    /// Compile the left operand of `//`, `||` or `&&` as the test it is. An
    /// element is brought into a form that reads the same twice, which is
    /// answered: its container is read when the choice picks it.
    // Cost: O(n), n = AST nodes of the operand.
    fn compile_choice_left(&mut self, left: &Expr) -> Option<Expr> {
        if !self.is_element_loop_source(left.peel_parens()) {
            self.compile_expr(left);
            return None;
        }
        self.outside_container_position(|c| {
            let held = c.hold_operand(left);
            c.compile_expr(held.as_ref().unwrap_or(left));
            held
        })
    }

    /// The choice picked its left operand, whose value is on the stack; `held`
    /// is what [`Self::compile_choice_left`] answered for it.
    // Cost: O(n), n = AST nodes of the operand.
    fn finish_choice_left(&mut self, left: &Expr, held: Option<Expr>, as_item: bool) {
        match held {
            Some(element) => {
                self.code.emit(OpCode::Pop);
                self.compile_choice_operand(&element, as_item);
            }
            None => self.emit_choice_branch_tag(left, as_item),
        }
    }

    // Cost: O(n), n = AST nodes of the topic.
    fn compile_choice_topic_as(&mut self, topic: &Expr, as_item: bool) {
        let Some(choice) = Self::topic_choice(topic) else {
            self.compile_expr(topic);
            return;
        };
        match choice {
            Choice::LeftIfTest {
                left,
                right,
                defined_test,
            } => {
                // `JumpIfNotNil` / `JumpIfTrue` peek: the winning left operand
                // stays on the stack.
                let held = self.compile_choice_left(left);
                let jump_left = self.code.emit(if defined_test {
                    OpCode::JumpIfNotNil(0)
                } else {
                    OpCode::JumpIfTrue(0)
                });
                self.code.emit(OpCode::Pop);
                self.compile_choice_operand(right, as_item);
                let jump_end = self.code.emit(OpCode::Jump(0));
                self.code.patch_jump(jump_left);
                self.finish_choice_left(left, held, as_item);
                self.code.patch_jump(jump_end);
            }
            Choice::LeftIfFalse { left, right } => {
                let held = self.compile_choice_left(left);
                self.code.emit(OpCode::Dup);
                let jump_left = self.code.emit(OpCode::JumpIfFalse(0));
                self.code.emit(OpCode::Pop);
                self.compile_choice_operand(right, as_item);
                let jump_end = self.code.emit(OpCode::Jump(0));
                self.code.patch_jump(jump_left);
                self.finish_choice_left(left, held, as_item);
                self.code.patch_jump(jump_end);
            }
            Choice::Ternary {
                cond,
                then_expr,
                else_expr,
            } => {
                self.compile_expr(cond);
                let jump_else = self.code.emit(OpCode::JumpIfFalse(0));
                self.compile_choice_operand(then_expr, as_item);
                let jump_end = self.code.emit(OpCode::Jump(0));
                self.code.patch_jump(jump_else);
                self.compile_choice_operand(else_expr, as_item);
                self.code.patch_jump(jump_end);
            }
        }
    }
}
