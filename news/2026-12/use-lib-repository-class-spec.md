# `use lib` can name a repository class

`use lib "CompUnit::Repository::Tar#archive.tar.gz"` now puts a new instance
of the named repository class (built with the spec's path as its `prefix`) at
the head of `$*REPO`'s chain, as rakudo does; mutsu made it a FileSystem
repository over a directory that does not exist. Found with
CompUnit::Repository::Tar, whose tests then exposed more:

- `require 'file'` asks a repository class at the head of the chain to `load`
  the file, and `require`/`use` accept a `CompUnit` a repository built with
  `CompUnit::Loader.load-source`. Such a unit now compiles in GLOBAL rather
  than in the package of the method that called the loader, and its routines
  outlive that call. `require ... <&name>` finds a lexical `is export` routine
  of the unit in its export package.
- `CompUnit::Repository::Distribution.new($dist)` wraps any distribution
  object, and has `.id`, `.dist`, `.repo` and `.repo-name`.
- A repository class gets the role's `load`, `precomp-store` and
  `precomp-repository`.
- `state @a = $seq` with a Seq that has not run yet stored nothing.
- `CompUnit::DependencySpecification.new(:version-matcher(True))` turned the
  matcher into `Version.new('True')`, which matched no version.
