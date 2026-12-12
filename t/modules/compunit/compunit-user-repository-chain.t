use v6;
use Test;

plan 9;

# A repository class the program defines joins `$*REPO`'s chain through
# `CompUnit::RepositoryRegistry.use-repository`, and module resolution calls
# its own `need` (ADR-20604): it can refuse a module, and delegate every
# other one to the rest of the chain.

my @asked;

class Masker does CompUnit::Repository {
    has %.masked;
    method need($spec, |c) {
        @asked.push: $spec.short-name;
        die "masked: {$spec.short-name}" if %!masked{$spec.short-name};
        $!next-repo.need($spec, |c)
    }
    method loaded() { () }
    method id() { 'masker' }
    method path-spec() { 'masker#' }
}

require Pod::To::Text;

my $old-head = $*REPO;
my $masker = Masker.new(:masked{ 'Pod::To::Text' => True, 'Test::Never::There' => False });
is CompUnit::RepositoryRegistry.use-repository($masker), $masker,
    'use-repository answers the repository';
ok $*REPO === $masker, 'the user repository heads the chain';
ok $masker.next-repo === $old-head, 'its next-repo is the previous head';
ok $*REPO.repo-chain[0] === $masker, 'repo-chain starts with the user repository';

try require ::('Pod::To::Text');
is $!.message, 'masked: Pod::To::Text',
    'a module loaded already is refused by the link on a later require';

throws-like { EVAL 'use Pod::To::Text; 1' }, Exception, message => /'masked: Pod::To::Text'/,
    'a compile-time use asks the chain too';

$masker.masked<Pod::To::Text> = False;
lives-ok { require ::('Pod::To::Text') }, 'a delegated module loads';
is @asked.grep('Pod::To::Text').elems, 3, 'the link was asked on every request, loaded or not';

try require ::('Test::Never::There');
isa-ok $!, X::CompUnit::UnsatisfiedDependency,
    'a module nothing on the chain holds is not found';
