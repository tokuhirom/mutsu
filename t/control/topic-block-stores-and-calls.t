use Test;

plan 59;

# A block that uses its implicit `$_` and is called with an argument, as a
# callback is.
sub one(&f, $v) { my $r; for ^3 { $r = f($v) }; $r }
sub var(&f) { my $v = 1; f($v); f($v); $v }

my $s = 0;
is one({ $s += $_ }, 2), 6, '$s += $_ answers the sum';
is $s, 6, '... and stores it';
is one({ $s = $_ }, 9), 9, '$s = $_ answers the value';
is $s, 9, '... and stores it';
one({ $s++ }, 1);
is $s, 12, 'a block that ignores its argument';
one({ $s ~= $_ }, 'x');
is $s, '12xxx', '$s ~= $_';

my @a;
one({ @a.push($_) }, 4);
is-deeply @a, [4, 4, 4], '@a.push($_)';
one({ push @a, $_ }, 5);
is-deeply @a, [4, 4, 4, 5, 5, 5], 'push @a, $_';
@a = ();
one({ @a.push($_) }, [1, 2]);
is @a.elems, 3, 'an array is pushed as one item';
@a = ();
one({ @a.append($_) }, [1, 2]);
is @a.elems, 3, 'an array in a variable is appended as one item';
@a = ();
{ my &f = { @a.append($_) }; f([1, 2]); f((3, 4)); }
is @a.elems, 4, 'an array without a variable is spread';
@a = ();
{ my &f = { @a.push($_) }; for 1, 2, 3 -> $e { f($e) } }
is-deeply @a, [1, 2, 3], 'the elements a loop passes on';
{ my &f = { @a.push($_) }; my $v = 7; f($v); $v = 8; f($v); }
is-deeply @a, [1, 2, 3, 7, 8], 'the array holds copies';

my %h;
{ my &f = { %h{$_ % 3} = $_ }; my @r = (1..5).map({ my $x = $_; f($x) }); is-deeply @r, [1, 2, 3, 4, 5], '%h{...} = $_ answers the value'; }
is-deeply %h, %(1 => 4, 2 => 5, 0 => 3), '... and stores it';
{ my &f = -> $x { %h{$x % 3} = $x }; f($_) for 7, 8; }
is-deeply %h, %(1 => 7, 2 => 8, 0 => 3), 'the same with a parameter';
{ my &f = { %h{$_}++ }; f(1); f(1); f('n'); }
is %h<1>, 9, '%h{$_}++';
is %h<n>, 1, '... on a new key';

# Routines called with the topic.
sub twice($x) { $x * 2 }
sub bump($x is rw) { $x = $x + 1 }
sub raw(\x) { x = x + 10 }
sub slurp(*@r) { @r.elems }
sub capt(|c) { c.elems }
sub named(:$k) { $k }
sub opt($x, $y = 5) { $x + $y }
multi sub kind(Int $) { 'int' }
multi sub kind(Str $) { 'str' }

is one({ twice($_) }, 4), 8, 'a sub with a plain parameter';
is one({ twice($_) + 1 }, 4), 9, '... inside an expression';
is one({ opt($_) }, 4), 9, '... with a default';
is one({ kind($_) }, 4), 'int', 'a multi';
is one({ kind($_) }, 'a'), 'str', '... picks by the topic';
is one({ slurp($_) }, 4), 1, 'a slurpy';
is one({ capt($_, 1) }, 4), 2, 'a capture';
is one({ named(k => $_) }, 4), 4, 'a named argument';
is var({ bump($_) }), 3, 'an `is rw` parameter writes the variable passed';
is var({ raw($_) }), 21, 'so does a raw one';
is one({ twice $_ }, 4), 8, 'a call without parentheses';
is var({ bump $_ }), 3, '... of one with an `is rw` parameter';
is var({ $_++ }), 3, '$_++ writes it';
is var({ twice($_); $_ = $_ + 2 }), 5, '... and an assignment after a call';
is var({ my $y = twice($_); $y }), 1, 'a plain call leaves it';
dies-ok { my &f = { bump($_) }; f(5) }, 'a literal is not writable';

{
    my &g = sub ($x) { $x + 100 };
    is one({ g($_) }, 1), 101, 'a routine in a variable';
    my &w = sub ($x is rw) { $x = 50 };
    is var({ w($_) }), 50, '... with an `is rw` parameter';
}
{
    my sub inner($x) { $x - 1 }
    is one({ inner($_) }, 4), 3, 'a routine of the block around it';
    my sub inner-rw($x is rw) { $x = 70 }
    is var({ inner-rw($_) }), 70, '... with an `is rw` parameter';
}

# Reads of the topic after something wrote the variable it is.
my $v = 1;
sub set-v { $v = 40 }
{ my &f = { set-v(); $_ }; is f($v), 40, 'a callee wrote the variable'; }
$v = 1;
{ my &f = { $v = 5; $_ + 1 }; is f($v), 6, 'the block wrote it'; }
$v = 1;
{ my &f = { $v += 1; $_ * 10 }; is f($v), 20, '... with +='; }
$v = 1;
{ my &f = { $v++; "$_" }; is f($v), '2', '... with ++'; }
%h = a => 1;
{ my &f = { %h<a> = 9; $_ + 1 }; is f(%h<a>), 10, '... or the element'; }
$v = 1;
{ my &f = { my $r = 0; for ^2 { $r += $_; $v++ }; $r }; is f($v), 1, 'a loop has a topic of its own'; }

# Methods.
class C {
    has $.n = 0;
    method add($x) { $!n += $x }
    method set($x is rw) { $x = 33 }
    method each(&f) { f($_) for 1, 2, 3 }
}
my $c = C.new;
one({ $c.add($_) }, 2);
is $c.n, 6, 'a method takes the topic';
is var({ $c.set($_) }), 33, '... one with an `is rw` parameter its variable';
$s = 0;
$c.each({ $s += $_ });
is $s, 6, 'a block given to a method';
@a = ();
$c.each({ @a.push(twice($_)) });
is-deeply @a, [2, 4, 6], '... that calls a sub';

# The block's `$_` is its own.
{ my $k = 0; my &f = { $k = $_ }; $_ = 'outer'; f('inner'); is $k, 'inner', '$_ is the argument'; is $_, 'outer', "... not the caller's topic"; }
given 'given' { my &f = { @a.push($_) }; f('arg'); is @a.tail, 'arg', 'inside a `given`'; is $_, 'given', '... whose topic stays'; }

# Containers in, containers out.
{ my @q = 1, 2; my $t; my &f = { $t = $_ }; f(@q); $t[0] = 9; is @q[0], 9, 'an array stored through $_ is the same array'; }
{ my $x = 3; my &f = { $_ }; f($x) = 4; is $x, 4, 'the value of { $_ } is the variable'; }
{ my $x = 3; my &f = { $s = 1; $_ }; f($x) = 4; is $x, 4, '... after a store too'; }

# Junctions, types and undefined values.
is-deeply one({ $s = twice($_) }, 1|2).gist, 'any(2, 4)', 'a junction';
{ my &f = { $s = $_ }; f(Int); ok $s === Int, 'a type object'; }
{ my &f = { @a.push($_) }; f(Any); ok @a.tail === Any, '... pushed'; }
throws-like { my &f = { $s = $_ }; f(1, 2) }, X::AdHoc, 'too many arguments';
