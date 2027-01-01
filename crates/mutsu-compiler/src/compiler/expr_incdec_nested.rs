use super::*;
use crate::opcode::compound_store_sites::CompoundStore;

/// The expression at the bottom of an element chain, looking through both
/// subscripts and parentheses: `f()` for `f()[0]<k>`, the declaration for
/// `(constant w = [1, 2])[0]`.
// Cost: O(d), d = subscript and paren depth.
fn elem_chain_root(expr: &Expr) -> &Expr {
    let mut expr = expr;
    loop {
        match expr {
            Expr::Index { target, .. } | Expr::Grouped(target) => expr = target,
            other => return other,
        }
    }
}

/// Whether parentheses appear anywhere along `expr`'s element chain.
// Cost: O(d), d = subscript and paren depth.
fn elem_chain_has_parens(expr: &Expr) -> bool {
    let mut expr = expr;
    loop {
        match expr {
            Expr::Index { target, .. } => expr = target,
            Expr::Grouped(_) => return true,
            _ => return false,
        }
    }
}

/// `expr`'s element chain with its root (see [`elem_chain_root`]) replaced by
/// `root`; the parentheses around the old root go with it.
// Cost: O(d), d = subscript and paren depth.
fn with_elem_chain_root(expr: &Expr, root: &Expr) -> Expr {
    let mut subscripts = Vec::new();
    let mut expr = expr;
    loop {
        match expr {
            Expr::Index {
                target,
                index,
                is_positional,
                ..
            } => {
                subscripts.push((index, *is_positional));
                expr = target;
            }
            Expr::Grouped(inner) => expr = inner,
            _ => break,
        }
    }
    subscripts
        .into_iter()
        .rev()
        .fold(root.clone(), |target, (index, is_positional)| Expr::Index {
            target: Box::new(target),
            index: index.clone(),
            is_positional,
            spelling: Default::default(),
        })
}

/// For an element chain rooted in a package stash (`Foo::<%reg><x>`): the
/// stash's entry (`Foo::<%reg>`) and the chain below it rooted at a
/// placeholder variable (the caller swaps in the temporary that holds the
/// entry), or `None` when the chain has no subscript below the entry or is
/// rooted elsewhere.
// Cost: O(d), d = subscript and paren depth.
fn stash_entry_root(expr: &Expr) -> Option<(Expr, Expr)> {
    let mut levels = Vec::new();
    let mut cur = expr;
    loop {
        match cur {
            Expr::Index {
                target,
                index,
                is_positional,
                ..
            } => {
                levels.push((index, *is_positional));
                cur = target;
            }
            Expr::Grouped(inner) => cur = inner,
            _ => break,
        }
    }
    if !matches!(cur, Expr::PseudoStash(_)) || levels.len() < 2 {
        return None;
    }
    let (entry, is_positional) = levels.pop()?;
    let entry = Expr::Index {
        target: Box::new(cur.clone()),
        index: entry.clone(),
        is_positional,
        spelling: Default::default(),
    };
    let below = levels.into_iter().rev().fold(
        Expr::Var(String::new()),
        |target, (index, is_positional)| Expr::Index {
            target: Box::new(target),
            index: index.clone(),
            is_positional,
            spelling: Default::default(),
        },
    );
    Some((entry, below))
}

impl Compiler {
    /// `++`/`--` on an element whose chain is rooted in something other than
    /// a variable: a call (`f()[0]++`, `$o.h<k>++`) or a declaration
    /// (`(constant w = [1, 2])[0]++`).
    ///
    /// The nested increment reads the element and then writes it back with an
    /// `IndexAssign`, so it compiles the element's container twice. For a
    /// variable that is only two lookups, but any other root ran twice: a call
    /// had its side effects doubled, and a `constant` declaration was
    /// redeclared, which is a compile-time error (#10582). Evaluate the root
    /// once instead, binding it to a temporary, and increment the same chain
    /// rooted at that temporary. Binding (not assigning) keeps the root's own
    /// container, so the write lands in it.
    ///
    /// `wrap` rebuilds the increment around the rewritten element. Returns
    /// `false`, emitting nothing, when the root is a variable that no
    /// parentheses wrap.
    // Cost: O(d) compile time, d = subscript and paren depth.
    pub(super) fn compile_incdec_through_bound_root(
        &mut self,
        expr: &Expr,
        wrap: impl FnOnce(Expr) -> Expr,
    ) -> bool {
        // `(state %h){$k}++`: declare, then increment the variable's element.
        if matches!(elem_chain_root(expr), Expr::DoStmt(_))
            && let mut chain = expr.clone()
            && let Some(decl) = crate::ast::declared_root::take_declared_root(&mut chain)
        {
            self.compile_expr(&Expr::desugar_block(vec![
                Stmt::Expr(decl),
                Stmt::Expr(wrap(chain)),
            ]));
            return true;
        }
        // `%h{f()}{g()}++`: evaluate each subscript once, from left to right.
        if let Expr::Index { index, .. } = expr
            && let mut chain = expr.clone()
            && let Expr::Index { target, .. } = &mut chain
            && let mut body =
                crate::rakuast::compound::expansion::hoist_inner_subscripts(target, index)
            && (!body.is_empty() || calls_block_below(expr))
        {
            if let Expr::Index {
                target,
                index,
                is_positional: true,
                ..
            } = &mut chain
                && crate::rakuast::compound::is_position_block(index)
            {
                let position = crate::rakuast::compound::block_position(target, index);
                let (declaration, held) = crate::ast::call_result::bind_call_result(position);
                body.push(declaration);
                **index = held;
            }
            body.push(Stmt::Expr(wrap(chain)));
            self.compile_expr(&Expr::desugar_block(body));
            return true;
        }
        // An element below a package stash's entry (`GLOBAL::<%Z><a>++`) is
        // an element of the package variable the entry names, incremented as
        // `%GLOBAL::Z<a>++` is (#18204).
        if !matches!(
            expr,
            Expr::Index { target, .. } if matches!(target.as_ref(), Expr::PseudoStash(_))
        ) && let Some(chain) = super::stash_entry_var::chain_with_stash_entry_var(expr)
        {
            self.compile_expr(&wrap(chain));
            return true;
        }
        let root = elem_chain_root(expr);
        // A dynamic/lexical pseudo-stash entry written in one step
        // (`PROCESS::<$x>++`) is not a container to bind: the read-increment-
        // write path below stores through `IndexAssignPseudoStashNamed`, as
        // `PROCESS::<$x> += 1` does. A bound temporary holds a snapshot of
        // the stash, and the increment went into it (#18120). A package
        // stash's `$` entry (`GLOBAL::<$G>++`, `Foo::<$n>--`) is the package
        // variable, which the same path writes through `SetGlobal`; binding
        // the entry of a variable that does not exist yet had no container
        // to bind, and the increment was lost (#18127).
        if let Expr::Index { target, index, .. } = expr
            && let Expr::PseudoStash(stash) = target.as_ref()
            && let Expr::Literal(lit) = index.as_ref()
            && let Some(key) = lit.as_str()
            && (matches!(stash.as_str(), "MY::" | "PROCESS::" | "CALLER::LEXICAL::")
                || key.starts_with('$'))
        {
            return false;
        }
        // `CALLER::{$k}++`: the entry is the caller's variable, stored to by
        // name as well.
        if let Expr::Index { target, .. } = expr
            && let Expr::PseudoStash(stash) = target.as_ref()
            && super::runtime_key_store::is_caller_stash(stash)
        {
            return false;
        }
        if root.container_var_key().is_some() {
            // A variable root needs no temporary, but parentheses around it
            // (`(%h)<a><b>++`) hid it from the named-variable paths, and the
            // write-back then went nowhere. Drop them and compile the plain
            // chain.
            if !elem_chain_has_parens(expr) {
                return false;
            }
            self.compile_expr(&wrap(with_elem_chain_root(expr, root)));
            return true;
        }
        let tmp = crate::ast::call_result::step_root_name(self.code.constants.len());
        // A package stash root (`Foo::<%reg><x>++`): the stash is no container
        // to write through, but its entry (`Foo::<%reg>`, the shared `our %reg`)
        // is, so the temporary binds the entry and the chain continues below it.
        let (root, expr) = match stash_entry_root(expr) {
            Some((entry, below)) => (entry, below),
            None => (root.clone(), expr.clone()),
        };
        let expr = &expr;
        let bind_decl = Stmt::VarDecl {
            marks: Default::default(),
            anonymous: false,
            name: tmp.clone(),
            expr: root,
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: false,
            constant: None,
            bind: Some(crate::ast::bind_decl::BindKind::Scalar),
            where_constraint: None,
        };
        let incdec = wrap(with_elem_chain_root(expr, &Expr::Var(tmp)));
        self.compile_expr(&Expr::desugar_block(vec![
            crate::ast::var_marks::with_bound_mark(bind_decl),
            Stmt::Expr(incdec),
        ]));
        true
    }

    /// Compile prefix ++/-- on a nested index expression (e.g. `++$foo[0][0]`).
    /// `expr` is the full Index expression (the operand of UnaryOp).
    /// `increment` is true for ++, false for --.
    ///
    /// Strategy:
    /// 1. Read old value into tmp_val
    /// 2. PreIncrement/PreDecrement on tmp_val (returns new value, stores new)
    /// 3. Write back tmp_val via IndexAssign
    /// 4. Return the new value
    pub(super) fn compile_nested_prefix_incdec(&mut self, expr: &Expr, increment: bool) {
        let op = if increment {
            TokenKind::PlusPlus
        } else {
            TokenKind::MinusMinus
        };
        if self.compile_incdec_through_bound_root(expr, |elem| Expr::Unary {
            op,
            expr: Box::new(elem),
            word: false,
        }) {
            return;
        }
        if let Expr::Index {
            target,
            index,
            is_positional,
            ..
        } = expr
        {
            // Evaluate a non-trivial subscript once (`++@$a[$++]`), since both
            // the read and the write-back use it.
            if !matches!(index.as_ref(), Expr::Literal(_) | Expr::Var(_)) {
                let tmp_key = format!("__mutsu_nested_preincdec_key_{}", self.code.constants.len());
                let tmp_key_idx = self.code.add_constant(Value::str(tmp_key.clone()));
                self.compile_expr(index);
                self.emit_store_by_name(tmp_key_idx);
                let hoisted = Expr::Index {
                    target: target.clone(),
                    index: Box::new(Expr::Var(tmp_key)),
                    is_positional: *is_positional,
                    spelling: Default::default(),
                };
                return self.compile_nested_step_with_lane(&hoisted, increment, true, |this| {
                    this.compile_nested_prefix_incdec_hoisted(&hoisted, increment);
                });
            }
            self.compile_nested_step_with_lane(expr, increment, true, |this| {
                this.compile_nested_prefix_incdec_hoisted(expr, increment);
            });
        }
    }

    fn compile_nested_prefix_incdec_hoisted(&mut self, expr: &Expr, increment: bool) {
        if let Expr::Index {
            target,
            index,
            is_positional,
            ..
        } = expr
        {
            let tmp_val = format!("__mutsu_nested_preincdec_val_{}", self.code.constants.len());
            let tmp_val_idx = self.code.add_constant(Value::str(tmp_val.clone()));

            // 1. Read current value and store in tmp_val
            self.compile_expr(expr);
            // An `AT-POS` that is `is raw` answers the element's container. In
            // the temporary it would be stored into itself (a loop of cells).
            self.code.emit(OpCode::DerefContainer);
            self.emit_store_by_name(tmp_val_idx);

            // 2. PreIncrement/PreDecrement on tmp_val:
            //    - modifies tmp_val in place
            //    - pushes new value on stack
            if increment {
                self.code.emit(OpCode::PreIncrement(tmp_val_idx, None));
            } else {
                self.code.emit(OpCode::PreDecrement(tmp_val_idx, None));
            }
            // Stack now has new value; tmp_val also has new value
            // Save new value, we'll push it back at the end
            let tmp_new = format!("__mutsu_nested_preincdec_new_{}", self.code.constants.len());
            let tmp_new_idx = self.code.add_constant(Value::str(tmp_new));
            self.emit_store_by_name(tmp_new_idx);

            // 3. Write back the new value via IndexAssign (preserve subscript kind
            //    so `%h<a><b>` autovivifies a Hash, `@a[0][1]` an Array).
            let assign_expr = Expr::IndexAssign {
                target: target.clone(),
                index: index.clone(),
                value: Box::new(Expr::Var(tmp_val)),
                is_positional: *is_positional,
                spelling: Default::default(),
            };
            let start = self.code.ops.len();
            self.compile_expr(&assign_expr);
            self.code
                .mark_store(start, CompoundStore::step(false, increment));
            self.code.emit(OpCode::Pop);

            // 4. Push the new value as the result
            self.emit_read_by_name(tmp_new_idx);
        }
    }

    /// `++`/`--` (either side) on a multi-dimensional subscript
    /// (`@a[0;1]++`, `--%h{"a";1}` of a shaped hash): read the element, step
    /// it in a temp and write the temp back through the same subscript, as
    /// the single-index nested forms do. A subscript that is evaluated more
    /// than once (a call, `$++`) is hoisted into a temp first. Returns
    /// `false` for any other operand.
    pub(super) fn compile_multidim_incdec(
        &mut self,
        expr: &Expr,
        increment: bool,
        postfix: bool,
    ) -> bool {
        let Expr::MultiDimIndex {
            target,
            dimensions,
            is_positional,
        } = expr
        else {
            return false;
        };
        let seq = self.code.constants.len();
        let mut hoisted = Vec::with_capacity(dimensions.len());
        for (i, dim) in dimensions.iter().enumerate() {
            if matches!(dim, Expr::Literal(_) | Expr::Var(_) | Expr::Whatever) {
                hoisted.push(dim.clone());
                continue;
            }
            let tmp = format!("__mutsu_multidim_incdec_dim_{seq}_{i}");
            let tmp_idx = self.code.add_constant(Value::str(tmp.clone()));
            self.compile_expr(dim);
            self.emit_store_by_name(tmp_idx);
            hoisted.push(Expr::Var(tmp));
        }
        let element = Expr::MultiDimIndex {
            target: target.clone(),
            dimensions: hoisted.clone(),
            is_positional: *is_positional,
        };
        let tmp_val = format!("__mutsu_multidim_incdec_val_{seq}");
        let tmp_val_idx = self.code.add_constant(Value::str(tmp_val.clone()));
        let tmp_result_idx = self
            .code
            .add_constant(Value::str(format!("__mutsu_multidim_incdec_result_{seq}")));
        // The element's current value, stepped in a temp. The step leaves the
        // old value (postfix) or the new one (prefix) on the stack: keep it.
        self.compile_expr(&element);
        // An `AT-POS` that is `is raw` answers the element's container. In
        // the temporary it would be stored into itself (a loop of cells).
        self.code.emit(OpCode::DerefContainer);
        self.emit_store_by_name(tmp_val_idx);
        self.code.emit(match (postfix, increment) {
            (true, true) => OpCode::PostIncrement(tmp_val_idx, None),
            (true, false) => OpCode::PostDecrement(tmp_val_idx, None),
            (false, true) => OpCode::PreIncrement(tmp_val_idx, None),
            (false, false) => OpCode::PreDecrement(tmp_val_idx, None),
        });
        self.emit_store_by_name(tmp_result_idx);
        self.compile_expr(&Expr::MultiDimIndexAssign {
            target: target.clone(),
            dimensions: hoisted,
            value: Box::new(Expr::Var(tmp_val)),
            is_positional: *is_positional,
        });
        self.code.emit(OpCode::Pop);
        self.emit_read_by_name(tmp_result_idx);
        true
    }
}

/// Whether `element` is an element of an element whose position a block
/// answers (`@a[1][{ f() }]`).
// Cost: O(1).
fn calls_block_below(element: &Expr) -> bool {
    matches!(element, Expr::Index { target, index, is_positional: true, .. }
        if matches!(target.peel_parens(), Expr::Index { .. })
            && crate::rakuast::compound::is_position_block(index))
}
