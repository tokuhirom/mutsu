# String comparisons in compiled bodies (ADR-22989), and calls whose receiver
# is read again after the arguments.
use Test;

plan 24;

my $N = 700;

class S {
    has $.lo = 'b';
    has $.hi = 'y';
    has @.log;
    method within($c) { $c ge $!lo && $c le $!hi }
    method outside($c) { $c lt $!lo || $c gt $!hi }
    method is-a($c) { $c eq 'a' ?? 1 !! 2 }
    method not-a($c) { $c ne 'a' ?? 1 !! 2 }
    method order($a, $b) { $a lt $b ?? -1 !! $a gt $b ?? 1 !! 0 }
    method same($a, $b) { $a eq $b }
    method pick($a, $b) { my $m = $a; $m = $b if $b gt $m; $m }
    method named($c, :$to = 'm') { $c le $to }
    method count($s) { my $n = 0; for ^$s.chars -> $i { my $c = $s.substr($i, 1); $n = $n + 1 if $c eq 'a' }; $n }
    method grow($x is copy) { my $n = 0; for ^4 { $n = $n + 1 if $x lt 'aaa'; $x = $x ~ 'a' }; "$n $x" }
    method sum($x is copy) { my $n = 0; for ^4 { $n = $n + $x; $x = $x + 1 }; $n }
}
my $s = S.new;

sub every(&code, @args) { my @r; for ^$N -> $i { @r[$i % @args.elems] = code(@args[$i % @args.elems]) }; @r.join(' ') }

is every({ $s.within($_) }, <a b m y z>), 'False True True True False', 'ge and le';
is every({ $s.outside($_) }, <a b m y z>), 'True False False False True', 'lt and gt';
is every({ $s.is-a($_) }, ['a', 'b', '', 'aa']), '1 2 2 2', 'eq with a literal';
is every({ $s.not-a($_) }, ['a', 'b', '', 'aa']), '2 1 1 1', 'ne with a literal';
is every({ $s.order($_, 'm') }, <a m z>), '-1 0 1', 'two parameters in order';
is every({ $s.same($_, 'm') }, <a m z>), 'False True False', 'two parameters, eq';
is every({ $s.pick($_, 'm') }, <a m z>), 'm m z', 'a parameter and a variable';
is every({ $s.named($_) }, <a m z>), 'True True False', 'a named parameter with its default';
is every({ $s.named($_, to => 'b') }, <a m z>), 'True False False', 'and given';
is every({ $s.named(to => 'b', $_) }, <a m z>), 'True False False', 'and written first';
is every({ $s.count($_) }, ['banana', '', 'xyz']), '3 0 0', 'in a loop';
is every({ $s.grow($_) }, ['', 'a']), '3 aaaa 2 aaaaa', 'an "is copy" parameter the loop writes';
is every({ $s.sum($_) }, [1, 2]), '10 14', 'and a number in one';

# Operands that are no plain strings.
is every({ $s.within($_) }, [5, 'c']), 'False True', 'a number stringifies';
is every({ $s.order($_, 10) }, [9, 10, 100]), '1 0 1', 'two numbers compare as strings';
is every({ $s.is-a($_) }, [any('a', 'b'), 'a']), '1 1', 'a junction threads';
class Named { has $.n; method Str { $!n } }
is every({ $s.is-a($_) }, [Named.new(n => 'a'), Named.new(n => 'b')]), '1 2', 'an object with its own Str';
is every({ $s.order($_, "e\x[301]") }, ["\xe9", "e", "f"]), '0 -1 -1', 'characters compare by code point, composed';

{
    my sub infix:<lt>($a, $b) { 'mine' }
    class O { method m($a, $b) { $a lt $b } }
    my $o = O.new;
    my $r;
    $r = $o.m('a', 'b') for ^$N;
    is $r, 'mine', 'a user lt in scope takes the call';
}

# A receiver read again, since a later argument can change it.
class Inner { has $.id; method take(:@p, :$j, :$context, :$f) { my %r = p => (@p[0] + 1, $!id), j => $j + 1; %r } }
class Outer {
    has $.in is rw;
    has $.n = 0;
    method swap($to) { $!n = $!n + 1; $!in = $to; 7 }
    method go(:@p is copy, :$j is copy) {
        if $.in {
            my %r = $.in.take(:@p, :$j, context => self, :!f);
            @p = |%r<p>;
            $j = %r<j>;
        }
        "@p[] $j"
    }
    method late($to) { my %r = $.in.take(p => [1], j => self.swap($to)); "%r<p>[1] %r<j>" }
}
{
    my $o = Outer.new(in => Inner.new(id => 'one'));
    my $r;
    $r = $o.go(p => [4], j => 5) for ^$N;
    is $r, '5 one 6', 'the receiver an argument could change';
    is Outer.new.go(p => [4], j => 5), '4 5', 'and none';
    my ($one, $two) = Inner.new(id => 'one'), Inner.new(id => 'two');
    my %seen;
    for ^$N -> $i { $o.in = $one; %seen{$o.late($two)}++ }
    is %seen.keys.sort.join(','), 'two 8', 'an argument that changes it';
    is $o.n, $N, 'and runs once';
    is $o.in.id, 'two', 'with the change left in place';
}
