# ADR-21780: `CompUnit::Repository::Locally` and `::Installable` as source-prelude roles

- **Status**: Accepted (2026-12-13, by the maintainer)
- **Issue**: [#21780](https://github.com/tokuhirom/mutsu/issues/21780)
- **Related**: [ADR-20604](20604-repository-chain-of-objects.md) (a user class that does
  `CompUnit::Repository` is a link of `$*REPO`'s chain; its role body is a source prelude)

## Context

rakudo has two more repository roles besides `CompUnit::Repository`:

- `CompUnit::Repository::Locally` (`src/core.c/CompUnit/Repository/Locally.rakumod`): a
  repository rooted at a directory. It has `$.prefix` (`is built(:bind)`) and the public
  `$.abspath`, `$.WHICH` and `$.path-spec` (`is built(False)`). Its `new(Any:D :$prefix)` keeps an
  `IO::Path` prefix as given and resolves anything else with `$*SPEC.rel2abs`, returns one
  instance per absolute path under a lock, and right after the `bless` calls `!SET-SELF`, which
  settles `abspath`, `WHICH` and `path-spec` (`short-id ~ '#' ~ abspath`, from the `short-id`
  the class gives). It also has `Str`/`gist`/`raku` multis, `source-file`, `id` (the SHA-1 of
  the `path-spec`, or of `path-spec ~ ',' ~ next-repo.id` when there is a next repository) and a
  required `short-id`.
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
2. The Locally prelude follows rakudo's role as written: the same public attributes and traits,
   `new(Any:D :$prefix, *%_)` passing the rest to `bless`, the instance cache serialized with a
   `Lock`, `!SET-SELF` called from `new` right after the `bless`, and `id` computed with
   `nqp::sha1` exactly as rakudo does. The cache is keyed by class name and absolute path: as in
   rakudo, two repository classes on one directory stay two objects.
3. The built-in `FileSystem`/`Installation` repositories keep their native implementations and
   keep claiming the roles through the catalogue. They do not take the source bodies.

## Consequences

- A user repository can be written as rakudo's are: `class R does CompUnit::Repository::Locally
  does CompUnit::Repository::Installable { method short-id { ... } ... }`.
- Two implementations of Locally's behaviour exist: the native one in the built-in
  repositories and the prelude. Their observable spellings (`Str`, `gist`, `raku`, `path-spec`)
  are kept the same, and a test pins the prelude's.
- The role a prelude declares is the same type as the catalogue's role name: a class composed
  in a compunit with the prelude passes a `CompUnit::Repository::Locally` constraint in a
  compunit without it, and the built-in `$*REPO` still smartmatches the role in a compunit that
  has the prelude. A test pins both directions.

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
