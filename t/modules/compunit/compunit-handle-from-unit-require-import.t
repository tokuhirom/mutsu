use v6;
use Test;

plan 5;

# A `require` with an import list from a unit a user repository built over a
# stash (`CompUnit::Handle.from-unit`) imports the listed symbols from the
# unit's `export-package<DEFAULT>`, not from the merged package (#21291).

my package Pkg21291 { our sub hi { 'package-hi' } }
my package Def21291 {
    our sub hi { 'exported-hi' }
    our sub greet { 'exported-greet' }
}
my package Exp21291 { }
Exp21291.WHO<DEFAULT> := Def21291;
Def21291.WHO<$answer> := 42;

my $unit := Stash.new;
$unit<Imp21291> := Pkg21291;
$unit<EXPORT> := Exp21291;
my $handle = CompUnit::Handle.from-unit($unit);

class Mem does CompUnit::Repository {
    method need($spec, |c) {
        return $!next-repo.need($spec, |c) unless $spec.short-name eq 'Imp21291';
        CompUnit.new(:short-name<Imp21291>, :handle($handle), :repo(self), :repo-id<mem-imp>)
    }
    method loaded() { () }
    method id() { 'mem' }
    method path-spec() { 'mem#' }
}

CompUnit::RepositoryRegistry.use-repository(Mem.new);

require Imp21291 <&hi &greet $answer>;
is hi(), 'exported-hi', 'a listed routine comes from the export package';
is greet(), 'exported-greet', 'so does a second one';
is $answer, 42, 'and a listed variable';
is Imp21291::hi(), 'package-hi', 'the merged package keeps its own routine';

throws-like { require Imp21291 <&nope> }, Exception,
    'a symbol the export package lacks is reported missing';
