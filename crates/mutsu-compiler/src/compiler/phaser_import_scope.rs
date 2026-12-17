//! The scope a phaser block gives the imports of a `use` in it (#20312).

use super::*;
use std::borrow::Cow;

impl Compiler {
    /// `body`, a `BEGIN`/`INIT`/`ENTER` phaser's, as the phaser compiles it.
    /// A block form (`BEGIN { use M; ... }`) whose body has a `use` becomes
    /// a block of its own: the import is lexical to it, as in any block, and
    /// the block's scope is what rolls it back out of the routine registry
    /// when the phaser ends. A statement form (`BEGIN use M;`, `bare`)
    /// imports into the enclosing scope, where its `BEGIN my $x` declares.
    // Cost: O(s), s = statements of `body`, plus a copy of `body` for a block
    // that has a `use`.
    pub(super) fn phaser_scoped_body(body: &[Stmt], bare: bool) -> Cow<'_, [Stmt]> {
        if !bare && Self::import_region_start(body).is_some() {
            Cow::Owned(vec![Stmt::Block(body.to_vec())])
        } else {
            Cow::Borrowed(body)
        }
    }
}
