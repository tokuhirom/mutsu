use Test;

# `Class.new(named...)` through the construction kernel for native
# `str`/`num`/`int` attributes and a `%` attribute with a nominal element type
# (ADR-22739, the Trie node shape). Repeated constructions take the kernel;
# each must answer as the general constructor does.

plan 13;

role T { }
class N does T { has $.x }
class C {
    has str $.key;
    has num $.value;
    has int $.count;
    has T %.children;
}

my %ch = a => N.new(x => 1);
my @made = (^5).map({ C.new(key => "k$_", value => 1e0 * $_, count => $_, children => %ch) });
is @made.map(*.key).join(','), 'k0,k1,k2,k3,k4', 'str attribute';
is @made[3].value, 3e0, 'num attribute';
is @made[4].count, 4, 'int attribute';
is @made[2].children<a>.x, 1, 'typed hash attribute holds the element';
is @made[2].children.of.^name, 'T', 'typed hash attribute keeps its element type';

%ch<b> = N.new(x => 2);
is @made[0].children.elems, 1, 'the attribute holds a copy of the argument';
@made[0].children<c> = N.new(x => 3);
is %ch.elems, 2, '... in both directions';

throws-like { C.new(key => 'k', children => %(q => 1)) }, X::TypeCheck::Assignment,
    'an element of the wrong type still fails';
throws-like { @made[1].children<d> = 5 }, X::TypeCheck::Assignment,
    'a later store into the attribute is still checked';

my $plain = C.new(key => 'z');
is $plain.value, 0e0, 'an unprovided num attribute is 0e0';
is $plain.children.elems, 0, 'an unprovided typed hash attribute is empty';
is C.new(value => 2e0, key => 'w').key, 'w', 'arguments in another order';

my class D { has str $.s is rw }
my $d = D.new(s => 'x');
$d.s = 'y';
is $d.s, 'y', 'an rw native attribute set by the kernel stays writable';
