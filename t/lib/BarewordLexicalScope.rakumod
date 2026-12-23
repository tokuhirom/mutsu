unit module BarewordLexicalScope;

# Routines reading a file-scope `constant` or class whose name the program
# also declares (t/routines/called-routine-bareword-own-scope.t).
constant LABEL = 'module';
my constant LIST = <m n>;
my class Thing { method where-from { 'module' } }

sub own-label(Int:D $a) is export { LABEL }
sub own-list(Int:D $a) is export { LIST.join(',') }
sub own-type(Int:D $a) is export { Thing.where-from }
multi sub own-label-multi(Int:D $a) is export { LABEL }
multi sub own-label-multi(Str:D $a) is export { LABEL }
