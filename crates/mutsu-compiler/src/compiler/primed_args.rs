//! The arguments of `&f.assuming(...)`, which keeps them for later calls.

use super::*;

impl Compiler {
    /// `args` of `.assuming` as the one argument `|\(...)`, when one of them
    /// has a container: the primed routine holds `$a` itself, so its calls see
    /// a later `$a = 5` and an `is rw` parameter writes `$a`.
    // Cost: O(a), a = arguments, plus copying them when one has a container.
    pub(super) fn primers_with_containers(&self, args: &[Expr]) -> Option<Vec<Expr>> {
        let has_container = |arg: &Expr| {
            matches!(
                arg.peel_parens(),
                Expr::Var(_) | Expr::Index { .. } | Expr::MultiDimIndex { .. }
            ) || self.scalar_decl_container_name(arg).is_some()
                || self.sigilless_local_container_name(arg).is_some()
        };
        args.iter().any(has_container).then(|| {
            vec![Expr::Unary {
                op: crate::token_kind::TokenKind::Pipe,
                expr: Box::new(Expr::CaptureLiteral(args.to_vec(), true)),
                word: false,
            }]
        })
    }
}
