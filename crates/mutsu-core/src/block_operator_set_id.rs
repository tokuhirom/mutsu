//! The id of the synthetic lexical import set a block's own operator
//! declarations bind in (#17771): the compiler builds it and the runtime
//! reads it, so it lives below both (ADR-22524 D3).

/// Leads the id of the synthetic lexical import set a block's own plain
/// operator declarations bind in (`Compiler::enter_block_operator_set`). The
/// rest of the id names the block (source file, line, statement index) and
/// lists the operators, comma-separated, after the last `\u{1}`.
pub const BLOCK_OPS_MARK: &str = "\u{1}block-ops\u{1}";

/// The operator names the block operator set `id` binds, or `None` when `id`
/// is not a block operator set.
// Cost: O(n), n = length of `id`.
pub fn block_operator_set_names(id: &str) -> Option<impl Iterator<Item = &str>> {
    let rest = id.strip_prefix(BLOCK_OPS_MARK)?;
    let (_, names) = rest.rsplit_once('\u{1}')?;
    Some(names.split(',').filter(|name| !name.is_empty()))
}

/// The import region key of the block whose operator set is `id`.
// Cost: O(n), n = length of `id`.
pub fn block_operator_set_region(id: &str) -> Option<&str> {
    let rest = id.strip_prefix(BLOCK_OPS_MARK)?;
    Some(rest.rsplit_once('\u{1}')?.0)
}
