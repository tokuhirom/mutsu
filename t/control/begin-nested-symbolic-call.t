use Test;

plan 8;

# A BEGIN nested in a routine that calls a routine through a symbolic lookup
# of a literal name (`&::('helper').()`) runs at parse time like one calling
# `helper()`: the lookup finds the routine the plain call names, which the
# run installs (#20166, ADR-20414 A2). A regex calling a token of the scope
# as a subrule keeps the BEGIN in the prologue until the run installs tokens;
# taking it at parse time died with "No such method".

my ($scope, $multi, $unit, $core, $closure, $inner, $missing, $token);

sub unit-helper($x) { "u$x" }

sub calls-scope { sub sym-helper { 'sym' }; BEGIN $scope = &::('sym-helper').() }
is $scope, 'sym', 'a routine of the scope';

sub calls-multi {
    multi sub mh(Int) { 'i' }
    multi sub mh(Str) { 's' }
    BEGIN $multi = &::('mh').(1) ~ &::("mh").('x');
}
is $multi, 'is', 'a multi family of the scope';

sub calls-unit { BEGIN $unit = &::('unit-helper').(1) }
is $unit, 'u1', 'a routine of the unit';

sub calls-core { BEGIN $core = &::('uc').('abc') }
is $core, 'ABC', 'a core routine';

sub calls-closure { my $k = 3; sub cl { $k }; BEGIN $closure = &::('cl').().raku }
is $closure, 'Any', 'a routine closing over a scope variable sees its static value';

sub calls-inner { sub o { 'outer' }; { sub o { 'inner' }; BEGIN $inner = &::('o').() } }
is $inner, 'inner', 'the innermost routine of the name';

sub calls-missing { BEGIN $missing = (try &::('no-such-routine').()) // 'none' }
is $missing, 'none', 'a name no scope declares fails as at run time';

sub with-token { my token t { x+ }; BEGIN $token = so 'axxb' ~~ /<t>/ }
ok $token, 'a token of the scope, used as a subrule';
