use Test;

# A closure passes a variable it captured to a parameter that takes the
# container. The write goes into that variable, also when the routine that
# calls the closure has a parameter of the same name (#25873).

plan 62;

sub calls($n, &c) { c(); $n }
sub calls-named(:$n, :&c) { c(); $n }
sub calls-deeper($n, &c) { calls("y", &c); $n }
multi calls-multi(Str $n, &c) { c(); $n }
class Caller { method calls($n, &c) { c(); $n } }

sub term(\h) { h = 5 }

{
    my $n = 1;
    is calls("x", { term($n) }), "x", 'the parameter of the routine that calls the block keeps its value';
    is $n, 5, '... and the captured variable is written';
}
{
    my $n = 1;
    is calls-named(n => "x", c => { term($n) }), "x", 'a named parameter';
    is $n, 5, '... and the variable';
}
{
    my $n = 1;
    is calls-deeper("x", { term($n) }), "x", 'a routine further up';
    is $n, 5, '... and the variable';
}
{
    my $n = 1;
    is calls-multi("x", { term($n) }), "x", 'a multi';
    is $n, 5, '... and the variable';
}
{
    my $n = 1;
    is Caller.calls("x", { term($n) }), "x", 'a method';
    is $n, 5, '... and the variable';
}
{
    my $n = 1;
    is calls("x", { EVAL 'term($n)' }), "x", 'a call in an EVAL';
    is $n, 5, '... and the variable';
}

# What the parameter looks like.
my @takers =
    'h++'              => (sub (\h) { h++ }, 2),
    'a second term'    => (sub (\h) { term(h) }, 5),
    'a typed term'     => (sub (Int \h) { h = 5 }, 5),
    'a where clause'   => (sub (\h where * > 0) { h = 5 }, 5),
    'is raw'           => (sub ($h is raw) { $h = 5 }, 5),
    'is rw'            => (sub ($h is rw) { $h = 5 }, 5),
    'a capture'        => (sub (|c) { c[0] = 5 }, 5),
    '*@a is raw'       => (sub (*@a is raw) { @a[0] = 5 }, 5),
    '+a'               => (sub (+a) { a[0] = 5 }, 5);
for @takers {
    my &taker = .value[0];
    my $n = 1;
    is calls("x", { taker($n) }), "x", "{.key}: the caller's parameter";
    is $n, .value[1], "{.key}: the variable";
}
{
    sub named(:$h is raw) { $h = 5 }
    my $n = 1;
    is calls("x", { named(h => $n) }), "x", "a named is raw: the caller's parameter";
    is $n, 5, 'a named is raw: the variable';
}

# What the variable holds.
for 10 ** 30, 1i, 1 .. 3, "text", Int -> $value {
    my $n = $value;
    is calls("x", { term($n) }) ~ $n, "x5", "a variable that holds {$value.raku}";
}

# The variable is a parameter itself, and the caller's is read-only.
sub copied($n is copy) { calls("x", { term($n) }) ~ $n }
sub shared($n is rw)   { calls("x", { term($n) }) ~ $n }
is copied(1), "x5", 'an `is copy` parameter';
my $outer = 1;
is shared($outer), "x5", 'an `is rw` parameter';
is $outer, 5, '... which is the variable of its caller';
sub read-only($n) { calls("x", { term($n) }) }
dies-ok { read-only(1) }, 'a read-only parameter refuses the assignment';

{
    my @seen;
    my $n = 1;
    my &g = { term($n) };
    for 8, 9 -> $n { g(); @seen.push: $n }
    is-deeply @seen, [8, 9], 'a loop variable of the name keeps its value';
}

# Methods, operators and a proto.
class Taker {
    method term(\h)          { h = 5 }
    method where(\h where * > 0) { h = 5 }
    method capture(|c)       { c[0] = 5 }
    method slurpy(*@a is raw) { @a[0] = 5 }
    method plus(+a)          { a[0] = 5 }
}
for <term where capture slurpy plus> -> $name {
    my $n = 1;
    is calls("x", { Taker."$name"($n) }), "x", "method $name: the caller's parameter";
    is $n, 5, "method $name: the variable";
}
sub infix:<puts>(\h, $value) { h = $value }
proto by-term(\h) {*}
multi by-term(Int \h) { h = 5 }
proto by-capture(|c) { {*} }
multi by-capture(Int \h) { h = 5 }
{
    my $n = 1;
    is calls("x", { $n puts 5 }), "x", "an operator: the caller's parameter";
    is $n, 5, 'an operator: the variable';
}
{
    my $n = 1;
    is calls("x", { by-term($n) }), "x", "a proto with a term: the caller's parameter";
    is $n, 5, 'a proto with a term: the variable';
}
{
    my $n = 1;
    is calls("x", { by-capture($n) }), "x", "a proto with a capture: the caller's parameter";
    is $n, 5, 'a proto with a capture: the variable';
}
{
    my $n = 1;
    is calls("x", { $n.&term }), "x", ".&term: the caller's parameter";
    is $n, 5, '.&term: the variable';
}
{
    my $n = 1;
    sub name-of(\h) { h.VAR.name }
    is calls("x", { is name-of($n), '$n', 'the container has the name of the variable' }), "x", '... with a caller that has the name';
}
