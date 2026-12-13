use Test;

# A unit that declares its own `CompUnit::Precompilation...` subclass still
# sees the core precompilation classes (Pod::To::Cached declares
# `class CompUnit::PrecompilationRepository::Document is
# CompUnit::PrecompilationRepository::Default`).

plan 4;

class CompUnit::PrecompilationRepository::Doc is CompUnit::PrecompilationRepository::Default {
    method kind { 'doc' }
}

is CompUnit::PrecompilationRepository::Doc.^mro.map(*.^name).List,
    <CompUnit::PrecompilationRepository::Doc CompUnit::PrecompilationRepository::Default Any Mu>,
    'the subclass inherits from the core Default repository';
is CompUnit::PrecompilationRepository::Doc.kind, 'doc', 'its own method works';
ok CompUnit::PrecompilationRepository::Doc.^can('try-load'), 'it inherits the core methods';

class CompUnit::PrecompilationStore::Mine is CompUnit::PrecompilationStore::File { }
ok CompUnit::PrecompilationStore::Mine ~~ CompUnit::PrecompilationStore, 'a store subclass does the store role';
