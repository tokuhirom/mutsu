use Test;

# An anonymous sub that reads a variable, or calls a sub, of the class or
# package body it is written in; and one that ends with a call.

plan 32;

sub twice($n) { $n * 2 }
sub thru(\x) is raw { x }

{
    my &f = sub ($n) { twice($n) };
    is f(4), 8, 'a sub that ends with a call' for ^2;
    my $v = 5;
    my &g = sub { thru($v) };
    is g(), 5, 'the value of the call' for ^2;
    dies-ok { g() = 6 }, 'is not its container';
    is $v, 5, 'which keeps its value';
    my @a = 1, 2;
    my &h = sub ($i) { @a.AT-POS($i) };
    is h(1), 2, 'a method call at the end' for ^2;
}

class Table {
    my @primes = 2, 3, 5, 7;
    my %names = a => 1, b => 2;
    my $base = 10;
    sub own($n) { $n + 100 }
    my &nth = sub (UInt:D $i) { @primes[$i] };
    my &named = sub ($k) { %names{$k} };
    my &based = sub ($n) { $base + $n };
    my &calls = sub (UInt:D $n) { own($n) };
    my &both = sub ($i) { own(@primes[$i]) };
    has &.g is rw;
    method nth($i) { &!g = &nth; self.g.($i) }
    method named($k) { &!g = &named; self.g.($k) }
    method based($n) { &!g = &based; self.g.($n) }
    method calls($n) { &!g = &calls; self.g.($n) }
    method both($n) { &!g = &both; self.g.($n) }
    method grow($n) { @primes.push($n) }
    method replace(*@n) { @primes = @n }
    method rename($k, $v) { %names{$k} = $v }
    method rebase($n) { $base = $n }
    method code { &nth }
}

my $t = Table.new;
for ^2 {
    is $t.nth(2), 5, 'an array of the class body';
    is $t.named('b'), 2, 'a hash of the class body';
    is $t.based(1), 11, 'a scalar of the class body';
    is $t.calls(1), 101, 'a sub of the class body';
    is $t.both(3), 107, 'both';
}
$t.grow(11);
is $t.nth(4), 11, 'an element pushed later';
$t.replace(1, 4, 9);
is $t.nth(2), 9, 'a new list';
$t.rename('b', 7);
is $t.named('b'), 7, 'a changed key';
$t.rebase(20);
is $t.based(1), 21, 'a changed scalar';

# The caller's own names do not answer.
{
    my @primes = <x y z>;
    my &nth = $t.code;
    is nth(1), 4, 'the caller has an array of the name' for ^2;
    my @got;
    for <a b> -> $primes { @got.push: nth(0) }
    is-deeply @got, [1, 1], 'also under a loop';
}

# A nearer declaration of the name wins over the class body's.
class Nearer {
    my @l = 1, 2, 3;
    method m { my @l = 7, 8, 9; my &f = sub ($i) { @l[$i] }; f(0) + f(1) }
    method o { my &f = sub ($i) { @l[$i] }; f(0) + f(1) }
}
is Nearer.m, 15, 'the array of the method' for ^2;
is Nearer.o, 3, 'the array of the class';

package Pack {
    my @p = 4, 5;
    our &at = sub ($i) { @p[$i] };
}
is Pack::at(1), 5, 'a package' for ^2;

role Counted {
    my @seen = 1, 2;
    has &.f = sub ($i) { @seen[$i] };
}
class C1 does Counted { }
is C1.new.f.(1), 2, 'a role body' for ^2;
