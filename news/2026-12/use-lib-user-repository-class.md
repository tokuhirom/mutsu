# `use lib "CLASS#PATH"` builds a repository class the program defines

`use lib "CompUnit::Repository::Lib#name(x)#/path"` took the whole spec as a
FileSystem directory, so a distribution that ships its own repository class
(CompUnit::Repository::Lib) could not put it on `$*REPO` (#21942). A spec whose
first segment names a known class now builds `CLASS.new(:prefix(PATH),
|%options)` and puts it at the head of the chain, as rakudo's
`CompUnit::RepositoryRegistry.repository-for-spec` does; `repository-for-spec`
itself answers such a spec the same way.
