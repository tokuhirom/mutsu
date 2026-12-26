use v6;
use Test;

# `CompUnit::PrecompilationRepository` is the role its implementations do
# (#24341).

plan 6;

ok CompUnit::PrecompilationRepository::Default ~~ CompUnit::PrecompilationRepository,
    '`Default` does the role';
sub first-precomp(--> CompUnit::PrecompilationRepository) {
    CompUnit::PrecompilationRepository::Default.new(
        store => CompUnit::PrecompilationStore::File.new(prefix => $*TMPDIR.add('no-such-store')))
}
isa-ok first-precomp(), CompUnit::PrecompilationRepository::Default, 'a return type accepts it';
is CompUnit::PrecompilationRepository::None.may-precomp, True, 'the role answers `may-precomp`';

class Own does CompUnit::PrecompilationRepository { }
is Own.new.may-precomp, True, 'a class of the program can do it';
ok Own.new ~~ CompUnit::PrecompilationRepository, '... and is accepted as one';

class CompUnit::PrecompilationRepository::Document is CompUnit::PrecompilationRepository::Default { }
ok CompUnit::PrecompilationRepository::Document ~~ CompUnit::PrecompilationRepository,
    'so is a subclass of `Default`';
