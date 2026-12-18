use Test;

# A method kernel tests the truth of a plain object, or asks its `.defined`,
# only when the object's class declares neither `Bool` nor `defined`
# anywhere in its MRO or its roles. Any class that does declare one answers
# through its own method, after the kernel has run hot on another class.

plan 11;

class N { has $.rank = 1 }
class Probe {
    method rank-of($a) { $a ?? $a.rank !! 0 }
    method has($a) { $a.defined ?? 1 !! 0 }
    method falsy($a) { !$a }
    method either($a, $b) { $a || $b }
}

my $p = Probe.new;
my $n = N.new(rank => 7);
my @r;
for ^300 { @r.push: ($p.rank-of($n), $p.has($n), $p.falsy($n)) }
is-deeply @r[*-1], (7, 1, False), 'plain object: hot ternary, .defined and !';
is $p.rank-of(N), 0, 'a type object is false';
is $p.has(N), 0, 'a type object is undefined';

class FalseBool { has $.rank = 5; method Bool { False } }
is $p.rank-of(FalseBool.new), 0, 'a class Bool answers the ternary';
ok $p.falsy(FalseBool.new), 'a class Bool answers !';

class Undef { has $.rank = 5; method defined { False } }
is $p.has(Undef.new), 0, 'a class defined answers .defined';
is $p.rank-of(Undef.new), 5, 'a class defined leaves the truth alone';

class Child is FalseBool { }
is $p.rank-of(Child.new), 0, 'an inherited Bool answers';

role FalseRole { method Bool { False } }
class Roled does FalseRole { has $.rank = 5 }
is $p.rank-of(Roled.new), 0, 'a role Bool answers';

is $p.either($n, 2).rank, 7, '|| keeps a true object';
is $p.either(FalseBool.new, 2), 2, '|| asks a class Bool';

