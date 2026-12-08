//! The parenthesized suffix after an attribute's name (`has Code
//! %.behaviors(Str)`), which rakudo accepts and discards (#20552).

use crate::parser::helpers::ws;
use crate::parser::parse_result::PError;
/// The input after the `)` of an attribute's parenthesized suffix, `input`
/// starting just after its `(` (see `has_decl`).
// Cost: O(n), n = length of the suffix.
pub(super) fn end(input: &str) -> Result<&str, PError> {
    let (mut rest, _) = ws(input)?;
    // A comma-separated list of expressions, a trailing comma allowed.
    while !rest.starts_with(')') {
        let (r, _) = crate::parser::expr::expression(rest)?;
        let (r, _) = ws(r)?;
        let Some(r) = r.strip_prefix(',') else {
            rest = r;
            break;
        };
        rest = ws(r)?.0;
    }
    rest.strip_prefix(')')
        .ok_or_else(|| PError::expected("')' closing the attribute's suffix"))
}
