use super::*;

impl Compiler {
    /// The hyper sees a list of values once a slice has been read. Keep
    /// the original subscript of each element alongside the instruction.
    // Cost: O(n + t), n = keys, t = total cost of encoding their paths.
    pub(super) fn note_slice_operands(&mut self, left: &Expr, right: &Expr) {
        let mut parts = Vec::new();
        for (side, expr) in [left, right].into_iter().enumerate() {
            let Expr::Index {
                target,
                index,
                is_positional,
                ..
            } = expr.peel_parens()
            else {
                continue;
            };
            let Expr::ArrayLiteral(keys) = index.peel_parens() else {
                continue;
            };
            // A Slip or computed list can change the positions of later
            // keys. Never evaluate a subscript again for a diagnostic.
            let Some(keys) = keys
                .iter()
                .map(Self::element_operand_key)
                .collect::<Option<Vec<_>>>()
            else {
                continue;
            };
            parts.resize(parts.len().max(keys.len() * 2), None);
            for (i, key) in keys.into_iter().enumerate() {
                parts[2 * i + side] = self.operand_path_from(target, vec![(*is_positional, key)]);
            }
        }
        if parts.iter().any(Option::is_some) {
            self.code
                .interp_part_names
                .push((self.code.ops.len() as u32 - 1, parts));
        }
    }
}
