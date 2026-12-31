//! A native value stored into a native variable of another kind. Rakudo
//! compiles `my num $y = $i` (both natives) to `nqp::coerce_in`, and
//! `my int $width = $format` to `nqp::coerce_si`, which parses a leading
//! integer ("8d" → 8, "abc" → 0) instead of raising, the "p5 semantics" core
//! code such as `Telemetry` relies on (#9824, #24992). A boxed source still
//! raises: the coercion is decided by the two static types.

use super::nqp_container_test::native_kind_of_type;
use super::*;

impl Compiler {
    /// The `nqp::` op a store of `value` into `target` converts with, when
    /// both are native values of different kinds.
    // Cost: O(n), n = operands of the expression.
    pub(super) fn native_store_coercion(&self, target: &str, value: &Expr) -> Option<&'static str> {
        if target.starts_with(['@', '%', '&']) {
            return None;
        }
        let to = self
            .local_types
            .get(target)
            .or_else(|| self.native_attribute_type(target))
            .and_then(|tc| native_kind_of_type(tc))?;
        match (self.stored_native_kind(value)?, to) {
            ('i', 'n') => Some("coerce_in"),
            ('i', 's') => Some("coerce_is"),
            ('n', 'i') => Some("coerce_ni"),
            ('n', 's') => Some("coerce_ns"),
            ('s', 'i') => Some("coerce_si"),
            ('s', 'n') => Some("numify"),
            _ => None,
        }
    }

    /// The kind (`'i'`, `'n'` or `'s'`) of the native value `value` is. An
    /// element of a native array is a reference, which rakudo does not
    /// convert.
    // Cost: O(n), n = operands of the expression.
    // ast-walkers: allow -- it reads the static type of one operator tree
    pub(super) fn stored_native_kind(&self, value: &Expr) -> Option<char> {
        let value = value.peel_parens();
        match value {
            Expr::Index { .. } | Expr::MultiDimIndex { .. } => None,
            Expr::Call { name, .. } => name
                .with_str(|name| self.native_views.get(&format!("&{name}")))
                .and_then(|tc| native_kind_of_type(tc)),
            // A unit that declares an operator may have replaced this one.
            Expr::Unary {
                op: TokenKind::Minus,
                expr,
                ..
            } if self.const_fold_enabled() => {
                self.stored_native_kind(expr).filter(|kind| *kind != 's')
            }
            _ => self
                .native_arg_type(value)
                .and_then(native_kind_of_type)
                .or_else(|| self.mixed_arithmetic_kind(value)),
        }
    }

    /// What `+`, `-` or `*` over two native numbers answers: `'n'` when one is
    /// a `num`.
    // Cost: O(n), n = operands of the expression.
    // ast-walkers: allow -- it reads the static type of one operator tree
    fn mixed_arithmetic_kind(&self, value: &Expr) -> Option<char> {
        let Expr::Binary {
            left,
            op: TokenKind::Plus | TokenKind::Minus | TokenKind::Star,
            right,
            ..
        } = value
        else {
            return None;
        };
        if !self.const_fold_enabled() {
            return None;
        }
        let kinds = (
            self.stored_native_kind(left)?,
            self.stored_native_kind(right)?,
        );
        match kinds {
            ('i', 'n') | ('n', 'i') | ('n', 'n') => Some('n'),
            ('i', 'i') => Some('i'),
            _ => None,
        }
    }

    /// Emit the conversion `coerce` of the value on the stack.
    // Cost: O(log o) at compile time, o = nqp ops.
    pub(super) fn emit_native_coercion(&mut self, coerce: &str) {
        if let Some(id) = crate::nqp_op_ids::nqp_op_id(coerce) {
            self.code.emit(OpCode::NqpOp { id, arity: 1 });
        }
    }

    /// Record whether a call of the routine `name`, declared here, answers a
    /// native value. A `multi` does when every candidate so far returns the
    /// same native type; the empty type stands for candidates that differ.
    // Cost: O(1).
    pub(super) fn note_native_return(&mut self, name: &str, returns: Option<&str>, multi: bool) {
        let mut native = returns.filter(|spec| native_kind_of_type(spec).is_some());
        if native.is_none() && !multi && self.native_views.is_empty() {
            return;
        }
        let key = format!("&{name}");
        if multi && self.native_views.get(&key).map(String::as_str) != native {
            let first = !self.native_views.contains_key(&key);
            native = native.filter(|_| first).or(Some(""));
        }
        match native {
            Some(spec) => self.native_views.insert(key, spec.to_string()),
            None => self.native_views.remove(&key),
        };
    }
}
