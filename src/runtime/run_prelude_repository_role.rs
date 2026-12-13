//! The `CompUnit::Repository` role's body, as real Raku source.
//!
//! The registry carries the role as a stub with its three required methods
//! (`runtime_init_builtin_roles`). A class the program composes it into (a
//! repository it puts on `$*REPO`'s chain, ADR-20604) also needs what
//! rakudo's role gives it: the `$.next-repo` link, which
//! `CompUnit::RepositoryRegistry.use-repository` sets, and the `resolve` and
//! `repo-chain` methods that follow it, `load` passed down the chain, and
//! the `precomp-store` / `precomp-repository` defaults (the type objects:
//! a repository of the program's own is not precompiled). Declared as
//! `GLOBAL::CompUnit::Repository` and injected into a compunit that composes
//! the role, like the other source preludes (`run_prelude_hash_ordered`).

use super::source_code_text::CodeText;
use super::*;

const REPOSITORY_ROLE_PRELUDE: &str = r#"
role GLOBAL::CompUnit::Repository {
    has $.next-repo is rw;
    method id { ... }
    method need(|) { ... }
    method loaded { ... }
    method resolve($spec) {
        self.next-repo ?? self.next-repo.resolve($spec) !! Nil
    }
    method repo-chain() {
        (self, |(self.next-repo ?? self.next-repo.repo-chain !! ()))
    }
    method load(IO::Path:D $file) {
        self.next-repo
          ?? self.next-repo.load($file)
          !! die("Could not find $file in:\n" ~ $*REPO.repo-chain.map(*.Str).join("\n").indent(4))
    }
    method precomp-store() { CompUnit::PrecompilationStore }
    method precomp-repository() { CompUnit::PrecompilationRepository }
}
"#;

impl Interpreter {
    /// Prepend [`REPOSITORY_ROLE_PRELUDE`] to a program (or module) that
    /// composes `CompUnit::Repository`. Skipped when the compunit declares
    /// the role itself. Parsed once and cached.
    // Cost: O(n) in the source scan, n = source bytes; the parse is once per process.
    pub(super) fn inject_repository_role_prelude(source: &CodeText<'_>, stmts: &mut Vec<Stmt>) {
        if !source.contains_name("does CompUnit::Repository")
            || source.contains_name("role CompUnit::Repository")
        {
            return;
        }
        use std::sync::OnceLock;
        static REPOSITORY_ROLE_STMTS: OnceLock<Vec<Stmt>> = OnceLock::new();
        let prelude = REPOSITORY_ROLE_STMTS.get_or_init(|| {
            crate::runtime::prelude_source::parse_prelude_source(REPOSITORY_ROLE_PRELUDE)
                .map(|(s, _)| s)
                .unwrap_or_default()
        });
        if prelude.is_empty() {
            return;
        }
        let mut combined = prelude.clone();
        combined.append(stmts);
        *stmts = combined;
    }
}
