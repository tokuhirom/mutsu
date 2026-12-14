use Test;

plan 10;

# A routine's own `my &name = ...` declaration, in a routine whose body
# creates closures (it runs in a light frame of its own, #20479).

sub make($n) { my &c = -> { $n * 2 }; c() }
is make(3), 6, 'my &c called by its bare name';
is make(5), 10, 'each call declares a fresh &c';

sub keep($n) { my &c = -> { $n }; &c }
my @subs = (1, 2, 3).map({ keep($_) });
is @subs.map({ .() }).join(','), '1,2,3', 'escaped closures keep their own binding';

sub fact($n) {
    my &f = -> $k { $k <= 1 ?? 1 !! $k * f($k - 1) };
    f($n)
}
is fact(5), 120, 'a self-recursive closure reaches itself through &f';

sub per-iter() {
    my @out;
    for 1..3 -> $i {
        my &g = -> { $i * 10 };
        @out.push: &g;
    }
    @out.map({ .() }).join(',')
}
is per-iter(), '10,20,30', 'a loop-body my &g is a fresh binding per iteration';

sub kebab($n) { my &build-it = -> { "x" x $n }; build-it() }
is kebab(3), 'xxx', 'a kebab-case code lexical';

sub reassign($n) {
    my &c = -> { 'first' };
    &c = -> { 'second' } if $n;
    c()
}
is reassign(1), 'second', 'a later &c = ... reassigns the declared variable';
is reassign(0), 'first', 'no reassignment keeps the declared closure';

# A `my &c` declaration must not clear the readonly mark of a parameter
# named `$c` (the code variable's key is `&c`, not `c`).
sub ro($c) { my &c = -> { 1 }; $c = 5; 'assigned' }
throws-like { ro(1) }, Exception, message => /readonly/,
    'my &c leaves parameter $c readonly';

sub nested($n) {
    my &inner = -> { $n + 1 };
    my &outer = -> { inner() * 2 };
    outer()
}
is nested(4), 10, 'a closure calls another declared code lexical';
