use Test;

plan 14;

# A routine with no parameters whose body creates closures or calls a code
# value (it takes the zero-argument fast call with a frame of its own,
# ADR-20479). Each shape is called several times so the cached fast call,
# not only the first resolution, serves it.

my $counter = 0;
sub bump() { my $step = 2; -> { $counter += $step } }
bump()() for ^3;
is $counter, 6, 'a closure writes an outer variable through its capture';

sub make() { my $v = 10; -> $x { $x + $v } }
is (^3).map({ make()($_) }).join(','), '10,11,12', 'a returned closure keeps its captured my';

sub early() {
    (1, 2, 3).map(-> $x { return "got $x" if $x == 2; $x }).eager;
    'none'
}
is early(), 'got 2', 'return from a closure returns from the routine';
is early(), 'got 2', 'a second call returns from the routine again';

sub inner-target() { -> { return 'from-inner' } }
sub caller-of() { my &c = inner-target(); c(); 'after' }
dies-ok { caller-of() }, 'a closure returning from a finished routine dies';

sub outer-ret() {
    my &r = -> { return 'outer' };
    helper(&r);
    'not reached'
}
sub helper(&cb) { cb(); 'helper' }
is outer-ret(), 'outer', 'a closure passed to another routine returns from its own';
is outer-ret(), 'outer', 'twice';

sub with-catch() {
    -> { die 'boom' }();
    CATCH { default { return 'caught' } }
    'not reached'
}
is with-catch(), 'caught', 'CATCH answers with return through a code-value call';
is with-catch(), 'caught', 'twice';

sub counter() { my $n = 0; -> { ++$n } }
my &a = counter();
my &b = counter();
a() for ^3;
is a(), 4, 'each call creates its own captured variable';
is b(), 1, 'a second closure is independent';

my $topic-seen;
sub topic() { $_ = 'mine'; -> { $topic-seen = $_ }() }
for <x> { topic(); is $_, 'x', 'the routine does not change its caller topic' }
is $topic-seen, 'mine', 'the closure sees the routine topic';

sub gather-in() { gather { take $_ * 2 for 1..3 } }
is gather-in().join(','), '2,4,6', 'a gather in a nullary routine';
