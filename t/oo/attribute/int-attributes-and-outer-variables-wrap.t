use Test;

plan 33;

# Rakudo computes with machine integers wherever it sees that both operands are
# native, also for an attribute and for a variable of a scope around a routine.

constant MAX = 9223372036854775807;
constant MIN = -9223372036854775808;

class Counter {
    has int $.v = 9223372036854775807;
    has $.next = $!v + 1;
    has int $!w = 3;
    has int $aliased = 9223372036854775807;
    has Int $!big = 9223372036854775807;
    method plus             { $!v + 1 }
    method chain            { $!v * 6364136223846793005 + 1442695040888963407 }
    method negated          { -$!v - 5 }
    method both             { $!v + $!v }
    method in-block         { my $f = { $!v + 1 }; $f() }
    method in-sub           { sub f { $!v + 1 }; f }
    method in-string        { "{$!v + 1}" }
    method accessor         { $.v + 1 }
    method alias            { $aliased + 1 }
    method boxed            { $!big + 1 }
    method default($x = $!v + 1) { $x }
    method update           { $!v += 5; $!v }
    method store            { $!w = $!v * 2; $!w }
}

is Counter.new.next, MIN, 'the initial value of another attribute';
is Counter.new.plus, MIN, '$!v + 1';
is Counter.new.chain, 4301930853896946210, 'a longer expression';
is Counter.new.negated, 9223372036854775804, 'negated';
is Counter.new.both, -2, 'two attributes';
is Counter.new.in-block, MIN, 'in a block';
is Counter.new.in-sub, MIN, 'in a sub in the method';
is Counter.new.in-string, ~MIN, 'in a string';
is Counter.new.accessor, MAX + 1, 'what an accessor answers is an Int';
is Counter.new.alias, MAX + 1, 'so is an attribute without a twigil';
is Counter.new.boxed, MAX + 1, 'and an Int attribute';
is Counter.new.default, MIN, 'the default of a parameter';
is Counter.new.update, -9223372036854775804, '$!v += 5';
is Counter.new.store, -2, '$!w = $!v * 2';

role Counts {
    has int $!v = 9223372036854775807;
    method plus { $!v + 1 }
}
class Counted does Counts { }
is Counted.new.plus, MIN, 'an attribute of a role';

my int $v = 9223372036854775807;
sub plus { $v + 1 }
sub nested { sub inner { $v + 1 }; inner }
sub defaulted($x = $v + 1) { $x }
sub shadowed($v) { $v + 1 }
sub shadowed-native(int $v, $x = $v + 1) { $x }
sub own { my $v = 9223372036854775807; $v + 1 }
class Outer {
    method plus { $v + 1 }
    has $.attribute = $v + 1;
}
is plus, MIN, 'in a sub';
is nested, MIN, 'in a sub in a sub';
is defaulted, MIN, 'in the default of a parameter';
is shadowed(MAX), MAX + 1, 'a parameter of the same name';
is shadowed-native(MAX), MIN, 'a native one';
is own, MAX + 1, 'a variable of the same name';
is Outer.new.plus, MIN, 'in a method';
is Outer.new.attribute, MIN, 'in the initial value of an attribute';

{
    my $v = 9223372036854775807;
    sub plus { $v + 1 }
    is plus, MAX + 1, 'the nearest declaration counts';
}

multi kind(int $) { 'int' }
multi kind(Int $) { 'Int' }
sub kind-of-sum { kind($v + 1) }
is kind-of-sum, 'int', 'the sum is a native argument';

# Updates from a sub.
{
    my int $n = 9223372036854775807;
    sub add { $n += 1; $n }
    sub multiply { $n = $n * 3; $n }
    is add, MIN, '+= in a sub';
    is multiply, MIN, '= in a sub';

    my int8 $small = 127;
    sub grow { $small += 1; $small }
    is grow, -128, 'a narrow type wraps to its width';

    my int $m = 3;
    my Int $big = 9223372036854775807;
    sub overflow { $m += $big }
    dies-ok { overflow }, 'an Int sum that does not fit is refused';
    is $m, 3, 'and not stored';
    sub literal { $m *= 9223372036854775807 * 5 }
    dies-ok { literal }, 'so is one of literals';
    is $m, 3, 'and not stored';
}

# A block started many times.
{
    my int $count = 0;
    my $lock = Lock.new;
    sub step { $lock.protect: { $count = $count + 1 } }
    await (^4).map: { start { step for ^50 } };
    is $count, 200, 'an update in a lock';
}
