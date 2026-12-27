//! The implicit `@_`/`%_` a signature-less routine body reads.

use super::Stmt;

/// Whether a signature-less routine or block with the body `stmts` takes the
/// implicit `*@_` / `*%_`, as `(positional, named)`.
///
/// The slurpy belongs to the innermost block that can take a signature, so
/// only the reads directly in the body count: `sub f { for 1 { say @_ } }`
/// declares no parameter. A `my @_` is the parameter declared again.
// Cost: O(n), n = size of the body's own placeholder scope.
pub fn auto_signature_uses(stmts: &[Stmt]) -> (bool, bool) {
    let reads = super::collect_unattached_placeholders(stmts);
    let takes = |name: &str| reads.iter().any(|ph| ph == name) || declares_args(stmts, name);
    (takes("@_"), takes("%_"))
}

/// Whether `my @_` / `my %_` (`name`) stands directly in `stmts`.
// Cost: O(n), n = number of statements.
pub fn declares_args(stmts: &[Stmt], name: &str) -> bool {
    stmts
        .iter()
        .any(|stmt| matches!(stmt.peel_parsed(), Stmt::VarDecl { name: own, .. } if own == name))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn uses(src: &str) -> (bool, bool) {
        auto_signature_uses(&crate::parser::parse_program(src).expect("parse").0)
    }

    #[test]
    fn a_read_counts_for_the_innermost_block() {
        assert_eq!(uses("say @_[0]"), (true, false));
        assert_eq!(uses("say %_<k> if @_"), (true, true));
        assert_eq!(uses("@_ = 1, 2"), (true, false));
        assert_eq!(uses("if 1 { say @_[0] }"), (false, false));
        assert_eq!(uses("for @_ { say %_<k> }"), (true, false));
        assert_eq!(uses("my &c = { @_ }; sub g { @_ }"), (false, false));
        assert_eq!(uses("my @_"), (true, false));
    }

    #[test]
    fn a_string_spelling_is_not_a_use() {
        assert_eq!(uses(r#"say "@_ %_"; say <$_ @_ %_>"#), (false, false));
    }
}
