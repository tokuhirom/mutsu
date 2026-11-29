use Test;

# A sigilless parameter bound on the positional-light call path keeps its
# readonly verdict in the frame's record when nothing but the routine's own ops
# can name its slot, instead of an env marker (#19455). Every reader those ops
# reach must still see it: a value argument is a readonly term, a variable
# argument writes through, and a writable parameter is not refused because of a
# same-named readonly one further up the call stack. Each check runs in a loop
# so the JIT-compiled bodies are exercised too.

plan 15;

sub assign(\v) { v = 1; 'wrote' }
sub incr(\v) { v++; 'wrote' }
sub compound(\v) { v += 1; 'wrote' }
sub dot-assign(\v) { v .= succ; 'wrote' }

for &assign, &incr, &compound, &dot-assign -> &f {
    my $refused = 0;
    for ^200 { try f(5); $refused++ if $! }
    is $refused, 200, "{&f.name} refuses a value argument";
}

{
    my $wrote = 0;
    for ^200 { my $x = 0; assign($x); $wrote++ if $x == 1 }
    is $wrote, 200, 'assignment writes through a variable argument';
}

{
    my @a = 0 xx 200;
    for @a { assign($_) }
    is @a.sum, 200, 'assignment writes through an Array element topic';
}

{
    sub value-type(\v) { v.VAR.^name }
    my $ints = 0;
    for ^200 { $ints++ if value-type(5) eq 'Int' }
    is $ints, 200, '.VAR of a readonly sigilless parameter is the value';
    my $x = 5;
    is value-type($x), 'Scalar', '.VAR of a parameter bound to a variable is its Scalar';
}

{
    sub store-into(\v) { v = 5, 6; v }
    is-deeply store-into([1]), [5, 6], 'a parameter bound to an Array assigns into it';
}

{
    sub rw-param($x is rw) { $x = 9 }
    sub pass-rw(\v) { rw-param(v) }
    throws-like { pass-rw(5) }, X::Parameter::RW,
        'a readonly sigilless parameter is no container for an is rw parameter';
    my $x = 0;
    pass-rw($x);
    is $x, 9, 'a parameter bound to a variable passes the container on';
}

{
    multi pick-rw($x is rw) { 'rw' }
    multi pick-rw($x) { 'ro' }
    sub via-multi(\v) { pick-rw(v) }
    my $x = 0;
    is via-multi(5) ~ via-multi($x), 'rorw',
        'multi dispatch sees whether the parameter has a container';
}

{
    sub inner(\w) { w = 2 }
    sub outer(\w) { inner(w) }
    my $refused = 0;
    for ^200 { try outer(5); $refused++ if $! }
    is $refused, 200, 'a readonly parameter stays readonly through another sigilless call';
    my $y = 0;
    outer($y);
    is $y, 2, 'a writable parameter stays writable through another sigilless call';
}

{
    sub set-seven(\v) { v = 7 }
    sub shadowed(\v) {
        my $z = 0;
        set-seven($z);
        try { v = 3 }
        ($! ?? 'outer-ro' !! 'outer-rw') ~ " $z";
    }
    is shadowed(1), 'outer-ro 7',
        'an inner writable parameter of the same name neither leaks nor is refused';
}
