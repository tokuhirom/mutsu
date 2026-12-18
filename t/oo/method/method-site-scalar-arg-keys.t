use Test;

# A method call site caches its plan keyed by the argument types. An Int,
# Num, Str or Bool argument compares its type directly; each change of type
# must still reach the right check.

plan 8;

class P {
    method m($a) { $a.^name }
    method t(Int $x) { $x + 1 }
    multi method mm(Int $x) { 'int' }
    multi method mm(Str $x) { 'str' }
}

my $o = P.new;
my @got;
for 1, 'a', 2.5e0, True, 3, P.new -> $v { @got.push: $o.m($v) }
is @got.join(','), 'Int,Str,Num,Bool,Int,P', 'plain method sees each argument type';

my $s = 0;
$s += $o.t($_) for ^5;
is $s, 15, 'typed parameter over repeated Int calls';
throws-like { for 1, 2, 'x' -> $v { $o.t($v) } }, X::TypeCheck::Binding::Parameter,
    'a Str after Ints still fails the Int check';
throws-like { for 1, 2, 1.5e0 -> $v { $o.t($v) } }, X::TypeCheck::Binding::Parameter,
    'a Num after Ints still fails the Int check';

my @mm;
for 1, 'a', 2, 'b' -> $v { @mm.push: $o.mm($v) }
is @mm.join(','), 'int,str,int,str', 'multi method alternates by argument type';

is $o.t(2**70), 2**70 + 1, 'a big Int keys as Int';
my $big = 0;
$big = $o.t($_) for 1, 2**70;
is $big, 2**70 + 1, 'small then big Int at one site';
is (gather for 1, Int -> $v { take $o.m($v) }).join(','), 'Int,Int', 'type object keys apart from a value';
