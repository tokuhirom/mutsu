# User repositories that read their own sources

A repository class the program puts on `$*REPO` (with
`use lib "CompUnit::Repository::Tar#archive.tar.gz"`, say) can now serve
modules it reads itself. Found with CompUnit::Repository::Tar:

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
