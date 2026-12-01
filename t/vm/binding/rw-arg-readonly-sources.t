use Test;

# ADR-19693 D2: a source with no container of its own -- a scalar bound to a
# value, a readonly alias, a readonly pointy `for` parameter -- reaches a
# callee as a value. An `is rw` parameter refuses it and a multi whose only
# candidate is `is rw` does not match it. A later `:=` makes the variable a
# container alias again. Every expectation is rakudo 2026.11's answer.

plan 24;

sub inc($x is rw) { $x++ }
multi minc($x is rw) { $x++ }
sub fails(&f) { try { f(); return 'ok' }; $!.^name }

# Bound to a value.
is fails({ my $i := 5; inc($i) }), 'X::Parameter::RW', 'value-bound scalar to is rw';
is fails({ my $i := 5; minc($i) }), 'X::Multi::NoMatch', 'value-bound scalar to an is rw multi';
is fails({ my $i := 2 + 3; minc($i) }), 'X::Multi::NoMatch', 'bound to an operator result';
is fails({ my $i := 'a' ~ 'b'; minc($i) }), 'X::Multi::NoMatch', 'bound to a string result';

# A readonly alias of a readonly parameter.
sub alias-inc($p) { my $y := $p; inc($y) }
is fails({ alias-inc(1) }), 'X::Parameter::RW', 'readonly alias to is rw';
sub alias-minc($p) { my $y := $p; minc($y) }
is fails({ alias-minc(1) }), 'X::Multi::NoMatch', 'readonly alias to an is rw multi';
sub param-minc($p) { minc($p) }
is fails({ param-minc(1) }), 'X::Multi::NoMatch', 'readonly parameter to an is rw multi';

# A readonly pointy `for` parameter.
is fails({ for 1, 2 -> $x { inc($x) } }), 'X::Parameter::RW', 'loop parameter to is rw';
is fails({ for 1, 2 -> $x { minc($x) } }), 'X::Multi::NoMatch', 'loop parameter to an is rw multi';
{
    my @a = 1, 2;
    is fails({ for @a -> $x { minc($x) } }), 'X::Multi::NoMatch',
        'loop parameter over array elements to an is rw multi';
    is @a, [1, 2], '... and the elements are unchanged';
    my $v = 1;
    is fails({ for $v -> $x { inc($x) } }), 'X::Parameter::RW', 'loop parameter over a scalar';
    is $v, 1, '... and the scalar is unchanged';
    for @a <-> $x { inc($x) }
    is @a, [2, 3], 'a <-> loop parameter is still a writable alias';
    for @a -> $x is rw { inc($x) }
    is @a, [3, 4], 'an is rw loop parameter is still a writable alias';
}

# Captured by a closure.
sub cl() { my $i := 5; my &g = { inc($i) }; fails(&g) }
is cl(), 'X::Parameter::RW', 'a closure capturing a value-bound scalar';
sub clfor() { my $r; for 1 -> $x { my &g = { minc($x) }; $r = fails(&g) }; $r }
is clfor(), 'X::Multi::NoMatch', 'a closure capturing a loop parameter';

# A later `:=` rebinds the name to a container, even after the call textually.
sub rebind-later() { my $c = 0; my $i := 5; for ^2 { try inc($i); $i := $c }; $c }
is rebind-later(), 1, 'a rebind later in a loop makes the call write the new container';
sub alias-rebind($p) { my $c = 0; my $j := $p; for ^2 { try inc($j); $j := $c }; $c }
is alias-rebind(1), 1, 'the same for a readonly alias';

# A shadow is its own binding, and the block's end restores the outer one.
{
    my $i = 1;
    { my $i := 5; is fails({ inc($i) }), 'X::Parameter::RW', 'an inner value-bound shadow'; }
    inc($i);
    is $i, 2, 'the outer container is writable after the block';
    my $j := 5;
    { my $j = 1; inc($j); is $j, 2, 'an inner container shadow is writable'; }
}

# What still passes through.
sub rawp($x is raw) { $x }
is fails({ my $i := 5; rawp($i) }), 'ok', 'is raw binds the value';
{
    my $a = 1;
    my $b := $a;
    inc($b);
    is $a, 2, 'a bind to a container is a writable alias';
}
