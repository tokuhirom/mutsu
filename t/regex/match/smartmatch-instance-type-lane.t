use Test;
use NativeCall;

# `$obj ~~ T` for an instance against a type object, asked many times at
# the same site: the `~~` type lane answers repeats from the type-check
# memo, and must keep every answer the full smartmatch protocol gives.
# Expected values are the `raku` output.

plan 20;

role R { }
class A does R { }
class B is A { }
class Picky { method ACCEPTS($x) { $x ~~ Int } }
subset BigA of A where *.defined;

my @a = (A.new xx 3);
my @b = (B.new xx 3);

sub count-matches(@xs, $check) { +@xs.grep($check) }

is +(^5).grep({ A.new ~~ R }), 5, 'instance ~~ role, repeated';
is +(^5).grep({ B.new ~~ A }), 5, 'subclass instance ~~ parent, repeated';
is +(^5).grep({ A.new ~~ B }), 0, 'parent instance !~~ subclass, repeated';
is +(^5).grep({ A.new ~~ Positional:D }), 0, 'instance ~~ Positional:D, repeated';
is +(^5).grep({ A.new ~~ Any:D }), 5, 'instance ~~ Any:D, repeated';
is +(^5).grep({ A.new !~~ R }), 0, 'negated match, repeated';

my $hits = 0;
for ^5 { $hits++ if A.new ~~ Picky }
is $hits, 0, 'a type object with its own ACCEPTS is asked every time';
$hits = 0;
for ^5 { $hits++ if 42 ~~ Picky }
is $hits, 5, 'and answers for an Int';

$hits = 0;
for ^5 { $hits++ if A.new ~~ BigA }
is $hits, 5, 'a subset runs its where clause';

my $ca = CArray[num64].new;
$ca[3] = 1e0;
my $ci = CArray[int32].new;
$ci[1] = 2;
my @r;
for ^4 {
    @r.push: $ca ~~ CArray;
    @r.push: $ca ~~ CArray[num64];
    @r.push: $ca ~~ CArray[int32];
    @r.push: $ci ~~ CArray[num64];
    @r.push: $ca ~~ Positional:D;
}
is @r[^5].join(','), 'True,True,False,False,True', 'CArray matches, first round';
is @r[15..19].join(','), 'True,True,False,False,True', 'CArray matches, last round';

my @arr = 1, 2;
is +(^5).grep({ @arr ~~ CArray[num64] }), 0, 'an Array is not a CArray[num64]';
is +(^5).grep({ $ca ~~ Array }), 0, 'a CArray is not an Array';

class Later { }
my $later = Later.new;
is +(^3).grep({ $later ~~ R }), 0, 'before the role is added';
Later.^add_role(R);
Later.^compose;
ok Later.new ~~ R, 'after the role is added, a new instance does it';

my $x = A.new;
my @answers = (^3).map({ |($x ~~ A, $x ~~ R, $x ~~ Str) });
is @answers.map(*.so).join(','), 'True,True,False,True,True,False,True,True,False', 'mixed sequence';

class Num-ish is A { }
is +(^5).grep({ Num-ish.new ~~ A }), 5, 'a subclass declared later';
ok (Num-ish.new ~~ R), 'its role through the parent';
nok (Num-ish.new ~~ B), 'not a sibling';
is count-matches(@b, A), 3, 'grep with a type object';
