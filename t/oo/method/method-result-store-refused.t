use Test;

# A method called with arguments answers a value, which has no container.
# mutsu used to call the method again with the assigned value as its only
# argument (`$m.plus(1) = 2` ran `plus(2)`).

plan 17;

my @calls;
class M {
    has $.n is rw = 1;
    has %!h;
    method const($p) { @calls.push: $p; 5 }
    method same($p) { @calls.push: $p; $p }
    method plus($p) { @calls.push: $p; $p + 1 }
    method two($p, $q) { @calls.push: "$p $q"; $q }
    method at($k) is rw { %!h{$k} }
    method arr($p) { @calls.push: $p; state @a = 1, 2; @a }
    multi method m(Int $p) { @calls.push: "Int"; 1 }
    multi method m(Str $p) { @calls.push: "Str"; 1 }
}
my $m = M.new;

throws-like { $m.const(1) = 2 }, X::Assignment::RO, 'a constant';
is-deeply @calls, [1], '... the method ran once, with its own argument';
@calls = ();
dies-ok { $m.same(1) = 2 }, 'a parameter';
dies-ok { $m.same(1.5) = 2 }, '... that is a Rat';
is-deeply @calls, [1, 1.5], '... each ran once';
@calls = ();
throws-like { $m.plus(1) = 2 }, X::Assignment::RO, 'a computed value';
is-deeply @calls, [1], '... ran once';
@calls = ();
dies-ok { $m.two(1, 2) = 3 }, 'two arguments';
is-deeply @calls, ["1 2"], '... ran once, with both';
@calls = ();
dies-ok { $m.m(1) = "x" }, 'a multi method';
is-deeply @calls, ["Int"], '... picks by its own argument, not by the value';
@calls = ();

my $v = 1;
dies-ok { $m.same($v) = 2 }, 'a variable argument';
is $v, 1, '... keeps its value';

$m.at("a") = 3;
is $m.at("a"), 3, 'an rw method stores';
$m.n = 7;
is $m.n, 7, 'an rw accessor stores';
dies-ok { $m.n(1) = 9 }, 'an accessor takes no argument';
is $m.n, 7, '... and stores nothing';
