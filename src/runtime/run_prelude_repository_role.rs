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

/// rakudo's `CompUnit::Repository::Locally`
/// (`src/core.c/CompUnit/Repository/Locally.rakumod`): a repository rooted
/// at a directory (`$.prefix`), one instance per class and absolute path.
/// `new` settles `$.abspath`, `$.WHICH` and `$.path-spec` right after the
/// `bless`, from the `short-id` the class gives, as rakudo's `!SET-SELF`
/// does (#21780).
const LOCALLY_ROLE_PRELUDE: &str = r#"
role GLOBAL::CompUnit::Repository::Locally {
    use nqp;
    has IO::Path $.prefix is built(:bind);
    has Str $.abspath is built(False);
    has ValueObjAt $.WHICH is built(False);
    has Str $.path-spec is built(False);
    my %instances;
    my $instances-lock = Lock.new;
    method new(Any:D :$prefix, *%_) {
        my $abspath = $prefix ~~ IO::Path ?? $prefix.absolute !! $*SPEC.rel2abs($prefix.Str);
        my $io = $prefix ~~ IO::Path ?? $prefix !! $abspath.IO;
        my $key = self.^name ~ '|' ~ $abspath;
        $instances-lock.protect: {
            %instances{$key} //= do {
                my $repo = self.bless(:prefix($io), |%_);
                $repo!SET-SELF($abspath);
                $repo
            }
        }
    }
    method !SET-SELF(Str:D $abspath) {
        $!abspath = $abspath;
        $!WHICH = ValueObjAt.new(self.^name ~ '|' ~ $abspath);
        $!path-spec = self.short-id ~ '#' ~ $abspath;
        self
    }
    multi method Str(::?CLASS:D:) { $!abspath }
    multi method gist(::?CLASS:D:) { $!path-spec }
    multi method raku(::?CLASS:D:) { self.^name ~ '.new(prefix => ' ~ $!abspath.raku ~ ')' }
    method source-file(Str:D $name --> IO::Path:D) { $!prefix.add($name) }
    method id() {
        my $next = self.next-repo;
        nqp::sha1($next ?? $!path-spec ~ ',' ~ $next.id !! $!path-spec)
    }
    method short-id() { ... }
}
"#;

/// rakudo's `CompUnit::Repository::Installable`: a repository that installs
/// distributions. It does `CompUnit::Repository`, whose prelude is injected
/// with it (#21780).
const INSTALLABLE_ROLE_PRELUDE: &str = r#"
role GLOBAL::CompUnit::Repository::Installable does CompUnit::Repository {
    method install(|) { ... }
    method can-install() { ... }
    method installed() { }
}
"#;

impl Interpreter {
    /// Prepend [`REPOSITORY_ROLE_PRELUDE`] to a program (or module) that
    /// composes `CompUnit::Repository` (or `::Installable`, which does it),
    /// and the `::Locally` / `::Installable` preludes to one that composes
    /// those. Each is skipped when the compunit declares that role itself.
    /// Parsed once and cached.
    // Cost: O(n) in the source scan, n = source bytes; the parse is once per process.
    pub(super) fn inject_repository_role_prelude(source: &CodeText<'_>, stmts: &mut Vec<Stmt>) {
        use std::sync::OnceLock;
        static REPOSITORY_ROLE_STMTS: OnceLock<Vec<Stmt>> = OnceLock::new();
        static LOCALLY_ROLE_STMTS: OnceLock<Vec<Stmt>> = OnceLock::new();
        static INSTALLABLE_ROLE_STMTS: OnceLock<Vec<Stmt>> = OnceLock::new();
        let wants = |role: &str| {
            source.contains_name(&format!("does {role}"))
                && !source.contains_name(&format!("role {role}"))
        };
        let installable = wants("CompUnit::Repository::Installable");
        let locally = wants("CompUnit::Repository::Locally");
        let repository = (installable || source.contains_name("does CompUnit::Repository"))
            && !source.contains_name("role CompUnit::Repository");
        let mut combined = Vec::new();
        for (needed, cache, text) in [
            (repository, &REPOSITORY_ROLE_STMTS, REPOSITORY_ROLE_PRELUDE),
            (locally, &LOCALLY_ROLE_STMTS, LOCALLY_ROLE_PRELUDE),
            (installable, &INSTALLABLE_ROLE_STMTS, INSTALLABLE_ROLE_PRELUDE),
        ] {
            if !needed {
                continue;
            }
            let prelude = cache.get_or_init(|| {
                crate::runtime::prelude_source::parse_prelude_source(text)
                    .map(|(s, _)| s)
                    .unwrap_or_default()
            });
            combined.extend(prelude.iter().cloned());
        }
        if combined.is_empty() {
            return;
        }
        combined.append(stmts);
        *stmts = combined;
    }
}
