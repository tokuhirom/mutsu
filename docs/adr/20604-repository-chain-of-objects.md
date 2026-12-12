# ADR-20604: Module resolution walks a chain of repository objects

- **Status**: Accepted (2026-12-12, option A; maintainer decision: https://github.com/tokuhirom/mutsu/pull/21115#issuecomment-7644523768)
- **Issue**: [#20604](https://github.com/tokuhirom/mutsu/issues/20604)
- **Related**: [ADR-17558](17558-compile-time-use-loads-in-the-program-interpreter.md) (a `use` loads
  at parse time through the loader seam), [#20658](https://github.com/tokuhirom/mutsu/issues/20658)
  (`%?RESOURCES` follows the repository that loaded the unit), [docs/security.md](../security.md)
  (module search locations)

## 1. Context

rakudo's module search chain is a linked list of `CompUnit::Repository` objects. `$*REPO` is the
head; each link holds `next-repo`. `use`, `need` and `require` call `$*REPO.need($spec)`. A
built-in repository looks for the module itself and, when it does not have it, returns
`self.next-repo.need($spec)`. The last link throws `X::CompUnit::UnsatisfiedDependency`. Any class
that does `CompUnit::Repository` can be a link.

mutsu has two parallel structures:

- `ModuleState::lib_paths`, an `Arc<Vec<String>>` of path specs (a directory, or `inst#<dir>`).
  `use lib`, `-I`, `MUTSULIB`, `RAKULIB` and the site repository register into it.
  `resolve_module_path` (`src/runtime/run_modules.rs`) walks it, then the bundled batteries.
- A `$*REPO` chain of `CompUnit::Repository::FileSystem` / `::Installation` instances (`prefix`
  and `next-repo` attributes), built alongside it so the repository API (`.repo-chain`, `.need`,
  `.resolve`, `.candidates`) answers. `run_modules_bound_repo.rs` reads extra FileSystem links that
  a program bound into `PROCESS::<$REPO>` and searches their prefixes first.

The loader never calls a link's `need`. So a user class cannot take part:
`CompUnit::RepositoryRegistry.use-repository` refuses it ("a Masker cannot join the repository
chain", `src/runtime/methods_repo_registry.rs`), and a user link bound into `$*REPO` is skipped.
`CompUnit::Repository::Mask` (REA cluster e4da4b06) needs exactly this: it puts a link at the head
that dies for a masked module and delegates every other one.

Measured on rakudo 2026.11:

```raku
class Masker does CompUnit::Repository {
    method need($spec, |c) {
        note "need {$spec.short-name}";
        die "masked: {$spec.short-name}" if $spec.short-name eq 'Test';
        $!next-repo.need($spec, |c)
    }
    method loaded() { () }  method id() { 'masker' }  method path-spec() { 'masker#' }
}
require Test;                                   # loads Test
CompUnit::RepositoryRegistry.use-repository(Masker.new(:next-repo($*REPO)));
try require Test; say $!.message;               # masked: Test
```

1. **The chain is consulted on every `need`, even for a module already loaded.** The second
   `require Test` reaches the user link and dies; no process-wide "already loaded" short cut
   bypasses the head.
2. **A link installed at BEGIN time sees a later `use`.** `BEGIN use-repository(...)` followed by
   `use Test;` prints `need Test` during the parse.
3. **Not-found is reported by the tail**, listing the chain from the head: `Could not find
   JSON::Fast in: Masker<…> /root/.raku …`. A user link appears by its `gist`.
4. `$*REPO.repo-chain` starts with the user link.

(The issue's repro declares `has $.next-repo`, which rakudo rejects because the role already
provides that attribute; the snippet above is the corrected form.)

## 2. Options

### Option A — the chain is the only search structure (rakudo's model)

`$*REPO` is the source of truth. `use lib`, `-I`, `MUTSULIB`, `RAKULIB`, the site repository and
`use-repository` all prepend or append **links**. Resolution is `need` on the head:

- a **built-in link** (FileSystem, Installation) answers natively in Rust: it looks for the module
  under its prefix; on a hit it loads (or reuses) the unit and answers a `CompUnit`; on a miss it
  continues with its own `next-repo`. No Raku code runs and no method dispatch happens for a chain
  of built-in links;
- a **user link** (any other class doing `CompUnit::Repository`) has its `need` called through the
  VM's method call (`vm_call_method_with_values`); its usual `$!next-repo.need(...)` lands back in
  the native step of the next link;
- past the last link, the bundled batteries are tried (an implicit native tail, not a visible link,
  as today), then `X::CompUnit::UnsatisfiedDependency` lists the chain.

`lib_paths` stops being a second source of truth. It survives at most as a cache derived from the
chain (the prefixes of a leading run of built-in links), invalidated when `$*REPO` changes, for
the parse-time static scan and the worker threads that need a `Send` snapshot.
`run_modules_bound_repo.rs` (reading program-bound links off the side) is deleted: a bound link is
simply a link.

- **Pro**: one mechanism, exact rakudo semantics (points 1-4 above), `Mask`, `$*REPO` replacement and
  any custom repository work; `bound_repo_prefixes` and the `lib_paths`/chain drift disappear; the
  answer of a resolution is a link, which is the repository provenance #20658 needs.
- **Con**: the largest change; `need` must answer a `CompUnit` that the importer can import from,
  so the load pipeline splits into "resolve + load" (the link) and "import" (the `use`); every
  `require` of a loaded module walks the chain (an O(links) native walk, a few path probes —
  the module registry still answers the load itself).

### Option B — keep the path list, consult user links only when present

Keep `lib_paths` and today's resolver. When the chain holds a link that is not built in, walk the
chain from the head instead: built-in links answer natively, user links through the VM.

- **Pro**: the common case is untouched; a smaller first PR.
- **Con**: two resolvers that must agree (the path walk and the chain walk), the dual mechanism
  AGENTS.md counts as risk; the `lib_paths` vs. chain drift that `bound_repo_prefixes` papers over
  stays; provenance for #20658 still has to be bolted onto the path walk.

### Option C — user links only take part in `resolve`/`candidates`

Ask a user link which file to load (`resolve`), never its `need`.

- **Pro**: no `CompUnit` round trip.
- **Con**: not the API: `need` is the contract every user repository implements (`Mask` dies from
  `need`); `resolve` is optional. Rejected.

### Option D — keep refusing user links

- **Con**: `CompUnit::Repository::Mask` and every custom repository stay blocked. Listed for
  completeness.

## 3. Recommendation

**Option A.** It is the sound mechanism: a single chain, the one rakudo has, with built-in links
kept native so a program that never installs a user link pays nothing beyond a native walk.
Option B is cheaper today but leaves two resolvers to drift, which is how
`run_modules_bound_repo.rs` came to exist.

Decisions that follow from A and need the maintainer's confirmation:

1. **Consult the chain on every `need`** (rakudo point 1), not only on a module's first load. A
   built-in link answers a loaded module from the registry in O(1) after its path probe.
2. **A BEGIN-time `use-repository` or `PROCESS::<$REPO>` binding governs later parse-time `use`s**
   (point 2). The compile-time loader (ADR-17558) resolves through the same chain walk, so a user
   link's `need` runs during a compiling parse. That is running the program's own code, which is
   already trusted; an analysis parse (`src/analysis/`, LSP, `--dump-*`) uses the no-op loader and
   still runs nothing.
3. **The bundled batteries stay an implicit tail** after the visible chain, as now (BATTERIES.md:
   lowest priority), and do not appear in `repo-chain`.

Trust boundaries ([docs/security.md](../security.md)): no new search location is added. A user link
can load from anywhere, but only because the trusted program installed it; the default chain stays
`use lib` → `-I` → `MUTSULIB` → `RAKULIB` → installed → bundled.

## 4. Implementation plan (Option A)

Each slice is one PR, green on its own.

1. **The chain is the source of truth.** `use lib`, `-I`, `MUTSULIB`, `RAKULIB`, the site repository
   and parse-time `use lib` (`apply_parse_time_use_lib`) build links; `lib_paths` becomes a cache
   derived from the chain (rebuilt when the head changes). `bound_repo_prefixes` and
   `DEFAULT_REPO_HEAD_ATTR` go. Behaviour unchanged; pinned by the existing `t/modules/` repository
   tests and a new test that binds a FileSystem link with `PROCESS::<$REPO> :=` and `require`s
   through it.
2. **Native `need` starts at its own link.** `resolve_module_path` becomes `chain_need(head, spec)`:
   each built-in link probes its prefix and returns `(link, file, dist)`, else continues with its
   `next-repo`. The not-found error lists the chain from the head (rakudo point 3). The
   `(link, …)` result is what #20658 reads for `%?RESOURCES`.
3. **User links.** `use-repository` accepts any `CompUnit::Repository`; a non-built-in link's `need`
   is called through the VM; the `CompUnit` it answers is imported from (a `CompUnit` produced by a
   built-in link carries the registry key of the loaded unit). A `CompUnit` a user link builds by
   other means (`CompUnit::Handle.from-unit`) is a follow-up issue, refused with a clear error
   until then. Tests: the Masker repro above (mask, delegate, re-`require` of a loaded module,
   BEGIN-time install then `use`), as `t/modules/repository/user-repository-chain.t`.
4. **Ecosystem check.** Run `CompUnit::Repository::Mask`'s own test suite against `raku`, per
   `ecosystem-dist-fix`; file what it exposes.

Risks:

- the parse-time loader and worker threads read `lib_paths` today; slice 1 must keep a `Send`
  snapshot for them (a user link is not usable from a worker's snapshot; a worker that `require`s
  calls the chain on its own interpreter);
- error message texts change to rakudo's chain listing; update local tests to match `raku`.

Close condition for #20604: the Masker repro and `CompUnit::Repository::Mask`'s tests match `raku`.

## 5. Open questions

- mutsu's FileSystem probe also tries `<prefix>/lib/<Name>.rakumod`, which rakudo does not do for a
  prefix without a `META6.json` (`raku -I pl -e 'use PL'` with only `pl/lib/PL.rakumod`: "Could not
  find PL"; mutsu loads it). Slice 2 should measure whether anything depends on it; if so it is
  a divergence to record or retire, in its own issue.
