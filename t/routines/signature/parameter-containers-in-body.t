use Test;

# What a routine's body does to its parameters reaches the caller's containers,
# or is refused when the parameter holds none.

plan 5;

subtest 'a loop over a typed read-only parameter has no container' => {
    sub topic(Int $p) { for $p { $_ = 6 } }
    sub coerced(Int() $p) { for $p { $_ = 6 } }
    sub named(Int :$p) { for $p { $_ = 6 } }
    sub pointy(Int $p) { for $p -> $q is rw { $q = 6 } }
    throws-like { topic(3) }, Exception, 'the topic', message => /immutable/;
    throws-like { coerced("3") }, Exception, 'a coerced value', message => /immutable/;
    throws-like { named(p => 3) }, Exception, 'a named parameter', message => /immutable/;
    throws-like { pointy(3) }, X::Parameter::RW, 'an `is rw` loop parameter';
    sub copy(Int $p is copy) { for $p { $_ = 6 }; $p }
    is copy(3), 6, 'an `is copy` parameter is a container';
    sub rw(Int $p is rw) { for $p { $_ = 6 } }
    my Int $x = 3;
    rw($x);
    is $x, 6, 'so is an `is rw` one';
    sub elements(Positional $p) { for $p { $_++ } }
    my @a = 1,;
    elements(@a);
    is-deeply @a, [2], 'an array gives its elements';
}

subtest '`my $q := $p` for a parameter that holds an array or a hash' => {
    sub scalar($p is rw) { my $q := $p; $q = 8 }
    my $l = [5, 6];
    scalar($l);
    is-deeply $l, 8, 'an assignment to the alias reaches the variable';
    my @l = [5, 6], 1;
    scalar(@l[0]);
    is-deeply @l, [8, 1], 'an array element';
    my %h = a => { b => 1 };
    scalar(%h<a>);
    is-deeply %h, { a => 8 }, 'a hash element';
    sub back($p is raw) { my $q := $p; $p = 9; $q }
    my $m = [1];
    is-deeply back($m), 9, 'the alias sees an assignment to the parameter';
    sub twice($p is rw) { my $q := $p; my $r := $q; $r .= elems }
    my $n = [1, 2];
    twice($n);
    is-deeply $n, 2, 'an alias of the alias';
}

subtest '`*@p is raw` takes the pairs of a hash' => {
    sub list(*@p is raw) { @p.List }
    my %h = k => 1;
    is-deeply list(%h), (:k(1),), 'one hash';
    is-deeply list(2, %h), (2, :k(1)), 'a hash after a value';
    sub step(*@p is raw) { .value++ for @p }
    step(%h);
    is-deeply %h, { k => 2 }, 'the pairs hold the containers of the elements';
    sub assign(*@p is raw) { @p = 9, 8 }
    dies-ok { assign(%h) }, 'a pair takes no assignment';
    is-deeply %h, { k => 2 }, 'the hash is as it was';
}

subtest 'index 0 of a hash behind another name' => {
    sub store(\p, \v) { p[0] = v }
    my %h = k => 1;
    throws-like { store(%h, 5) }, X::Hash::Store::OddNumber, 'an odd list';
    store(%h, (b => 5));
    is-deeply %h, { b => 5 }, 'the assignment is one to the hash';
    my $p := %h;
    throws-like { $p[1] = 5 }, X::OutOfRange, 'any other index is out of range';
}

subtest 'a hash of another type stays one item in a Scalar' => {
    sub list(*@p is raw) { @p.elems }
    my $h = { a => 1, b => 2 };
    is list($h), 1, 'a hash in a scalar variable';
}
