# Fixture for t/modules/module-builtin-call-past-main-routine.t (#19976): a
# grammar action that calls the builtin `make` with a hash variable, as
# App::RaCoCo's INI actions do.

unit module MainShadowMake;

grammar G {
    token TOP { <kv>* }
    token kv  { (\w+) '=' (\w+) \n }
}

class A {
    method TOP($/) { my %hash = $<kv>».ast; make %hash; }
    method kv($/)  { make ~$0 => ~$1 }
}

our sub parse($s) is export { G.parse($s, :actions(A.new)).ast }

our sub joined(*@xs) is export { my @copy = @xs; join ',', @copy }
