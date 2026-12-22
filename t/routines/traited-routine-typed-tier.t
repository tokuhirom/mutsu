use Test;

# A routine carrying a trait runs on the same typed tier as the untraited one.
# Each routine is called several times from one site: the first calls and the
# calls through a linked site take different paths.

plan 19;

sub exported(Int:D $a) is export { my $s = $a; $s }
is (^4).map({ exported($_) }).join(','), '0,1,2,3', 'is export';

sub is-pure(Int:D $a) is pure { $a }
my @p;
@p.push(is-pure($_)) for ^4;
is @p.join(','), '0,1,2,3', 'is pure';

sub returns-int(Int:D $a) returns Int { $a }
my @r;
@r.push(returns-int($_)) for ^4;
is @r.join(','), '0,1,2,3', 'returns Int';

sub returns-wrong(Int:D $a) returns Str { $a }
for ^3 {
    throws-like { returns-wrong(1) }, X::TypeCheck::Return, "returns Str is still checked, call $_";
}

multi sub pick(Int $a) { 'first' }
multi sub pick(Int $b) is default { 'default' }
my @d;
@d.push(pick(1)) for ^3;
is @d.join(','), 'default,default,default', 'is default still decides the tie';

# A user trait that wraps the routine.
my $wrapped = 0;
multi sub trait_mod:<is>(Routine $r, :$counted!) {
    $r.wrap(-> |c { $wrapped++; callwith(|c) });
}
sub counted-sub(Int:D $a) is counted { $a }
my @c;
@c.push(counted-sub($_)) for ^4;
is @c.join(','), '0,1,2,3', 'a wrapped routine answers through its wrapper';
is $wrapped, 4, 'the wrapper runs on every call';

# A user trait that mixes a role in.
role Tagged { method tag { 'tagged' } }
multi sub trait_mod:<is>(Routine $r, :$tagged!) { $r does Tagged }
sub tagged-sub(Int:D $a) is tagged { $a }
my @t;
@t.push(tagged-sub($_)) for ^3;
is @t.join(','), '0,1,2', 'a routine with a mixed-in role runs';
is &tagged-sub.tag, 'tagged', 'and keeps the role';

# `is rw` returns the container, `is cached`-like state is per routine.
my $target = 1;
sub slot(Int:D $a) is rw { $target }
slot(1) = $_ for ^4;
is $target, 3, 'is rw still returns the container';

sub empty-body() is export { }
my @e;
@e.push(empty-body().defined) for ^3;
is @e.join(','), 'False,False,False', 'a body holding only its traits answers Nil';

sub quiet(Int:D $a) is hidden-from-backtrace { die "boom $a" }
sub loud(Int:D $a) is export { die "bang $a" }
for ^2 {
    try quiet(1);
    ok $!.backtrace.nice !~~ /'sub quiet'/, 'is hidden-from-backtrace stays hidden' if $_;
    try loud(1);
    ok $!.backtrace.Str ~~ /'sub loud'/, 'a traited routine is named in the backtrace' if $_;
}

sub counted-returns(Int:D $a) is export returns Int { return $a if $a > 1; 0 }
is (^4).map({ counted-returns($_) }).join(','), '0,0,2,3', 'return in a traited body';

# A candidate added to a core routine's family is reached from a typed body.
class Later { has $.v }
multi await(Later $l) { 'later ' ~ $l.v }
sub waits($x) is export { await($x) }
is waits(Later.new(v => $_)), "later $_", "an own candidate of a core family, call $_" for 1, 2;
is waits(Promise.kept(44)), 44, 'and the core candidate still answers its type';
