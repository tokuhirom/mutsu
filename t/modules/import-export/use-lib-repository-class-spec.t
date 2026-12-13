use Test;

# `use lib "CompUnit::Repository::X#PATH"` names a repository class of the
# program: rakudo's `CompUnit::RepositoryRegistry.repository-for-spec` puts
# `X.new(:prefix(PATH))` at the head of `$*REPO`'s chain, whose `need` and
# `load` then answer `require` (CompUnit::Repository::Tar). Checked against
# rakudo.

plan 7;

use lib $?FILE.IO.parent(2).sibling('lib-use-lib-repository-class').Str;
use CompUnit::Repository::InMemory;
use lib "CompUnit::Repository::InMemory#/nowhere";

my $head = $*REPO.repo-chain[0];
isa-ok $head, CompUnit::Repository::InMemory, 'the head of the chain is an instance of the named class';
is $head.prefix, '/nowhere', 'built with the spec\'s path as its prefix';
isa-ok $head.next-repo, CompUnit::Repository::FileSystem, 'chained in front of the previous head';
ok $head.precomp-repository ~~ CompUnit::PrecompilationRepository,
    'the role gives it a precomp-repository';

dies-ok { ::('InMemoryGreeter') }, 'nothing is loaded before the require';
{
    require ::('InMemoryGreeter') <&greet>;
    is greet(), 'hello from memory', 'require by name imports from the unit its need loaded';
}
{
    require 'mem/InMemoryGreeter.rakumod' <&greet>;
    is greet(), 'hello from memory', 'require of a file asks the head repository to load it';
}
