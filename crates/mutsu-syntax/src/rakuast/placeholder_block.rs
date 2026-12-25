//! A control statement's block whose parameters are its placeholders:
//! `if C { $^a }` is `if C -> $a { }` (#24057). The one place where such a
//! block gets the signature it stands for, so that a placeholder is bound,
//! refused and read-only as a written parameter is, and the block leaves `$_`
//! alone as a pointy block does.

use crate::ast::parsed::{BlockParams, ParsedBlock};
use crate::ast::{SrcSpan, Stmt};

/// `block` with the parameters its placeholders declare; any block without
/// placeholders, or with a signature, as it is.
// Cost: O(n log n), n = size of the block's own placeholder scope.
pub(super) fn with_placeholder_params(mut block: ParsedBlock) -> ParsedBlock {
    if !matches!(block.params, BlockParams::None) {
        return block;
    }
    let names = crate::ast::collect_placeholders_shallow(&block.body);
    if names.is_empty() {
        return block;
    }
    crate::ast::placeholder_names::bind_plain_names(&names, &mut block.body);
    let (_, mut defs) = crate::ast::placeholders::placeholder_param_defs(names, &block.body);
    block.params = if defs.len() == 1 && !defs[0].named && !defs[0].slurpy {
        let def = defs.remove(0);
        BlockParams::Topic {
            name: Some(def.name.clone()),
            def: Some(Box::new(def)),
        }
    } else {
        BlockParams::List(defs)
    };
    block
}

/// Whether a block with this `body` takes the value its statement hands it:
/// it reads a placeholder, or an `@_` that may be its own.
// Cost: O(n), n = size of the block's own placeholder scope.
pub(super) fn takes_value(body: &[Stmt]) -> bool {
    crate::ast::implicit_args::auto_signature_uses(body).0
        || !crate::ast::collect_placeholders_shallow(body).is_empty()
}

/// A block written to the left of a modifier, without a signature.
// Cost: O(1).
pub(super) fn plain_block(body: Vec<Stmt>) -> ParsedBlock {
    ParsedBlock {
        params: BlockParams::None,
        body,
        span: SrcSpan::NONE,
        blockoid: SrcSpan::NONE,
        list: SrcSpan::NONE,
    }
}
