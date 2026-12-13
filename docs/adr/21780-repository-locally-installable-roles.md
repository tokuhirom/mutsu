# ADR-21780: `CompUnit::Repository::Locally` and `::Installable` as source-prelude roles

- **Status**: Proposed
- **Issue**: [#21780](https://github.com/tokuhirom/mutsu/issues/21780)
- **Related**: [ADR-20604](20604-repository-chain-of-objects.md) (a user class that does
  `CompUnit::Repository` is a link of `$*REPO`'s chain; its role body is a source prelude)

## Context

rakudo has two more repository roles besides `CompUnit::Repository`:

- `CompUnit::Repository::Locally`: a repository rooted at a directory. It has `$.prefix`
  (an `IO::Path`) and private `$!abspath`/`$!WHICH`/`$!path-spec`, a `new(Str:D :$prefix)` that
  returns one instance per class and absolute path, `Str`/`gist`/`raku`/`WHICH` multis,
  `path-spec` (`short-id ~ '#' ~ abspath`), `source-file`, `id`, and a required `short-id`.
- `CompUnit::Repository::Installable`: does `CompUnit::Repository`, requires `install` and
  `can-install`, and provides `installed`.

`CompUnit::Repository::Lib` (an ecosystem distribution) is a user repository class that does
both and relies on Locally's `$!prefix` and `new(:prefix)`. In mutsu both names were only known
compound type names, so `also does CompUnit::Repository::Installable` died with "Unknown role".
The built-in `FileSystem` and `Installation` repositories already claim both roles in the class
catalogue (`~~ CompUnit::Repository::Locally` is true for them), but no role body exists for a
user class to compose.

## Decision

1. Both roles are written in Raku as source preludes, the way ADR-20604 provides
   `CompUnit::Repository`'s body (`run_prelude_repository_role.rs`). A compunit gets a prelude
   when its source composes the role (`does CompUnit::Repository::Locally` /
   `::Installable`) and does not declare it. Composing `::Installable` also brings in the
   `CompUnit::Repository` prelude, since Installable does it.
2. Locally's private state is derived from `$!prefix` on first use, not set in a `TWEAK`: a role
   submethod would clash with the composing class's own `TWEAK` (Lib has one). Its instance
   cache is keyed by class name and absolute path.
3. The built-in `FileSystem`/`Installation` repositories keep their native implementations and
   keep claiming the roles through the catalogue. They do not take the source bodies.

## Consequences

- A user repository can be written as rakudo's are: `class R does CompUnit::Repository::Locally
  does CompUnit::Repository::Installable { method short-id { ... } ... }`.
- Two implementations of Locally's behaviour exist: the native one in the built-in
  repositories and the prelude. Their observable spellings (`Str`, `gist`, `raku`, `path-spec`)
  are kept the same, and a test pins the prelude's.
- The prelude's `id` is the `path-spec`, not rakudo's SHA-1 over it. Every known user repository
  (Lib included) overrides `id`.

## Alternatives

- **Native roles with Rust method bodies.** They would match the built-in repositories' code
  path, but every method would need a native dispatch arm, and attributes in a native role are
  not supported. The source prelude is how `CompUnit::Repository` itself is done.
- **Make `FileSystem`/`Installation` compose the prelude roles.** Their state lives in native
  structs (the repository chain of ADR-20604). Moving it onto role attributes would be a rewrite
  of the chain for no user-visible gain.

## Open questions

- `CompUnit::Repository::Lib` also subclasses `Distribution::Path`, which mutsu does not yet
  provide as an inheritable class. That is a separate issue and not part of this decision.
