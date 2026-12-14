use Test;

# A `my sub` nested in a routine reads the routine's lexicals as free
# variables. A hot loop over such a read runs on the native loop kernel; these
# check that every shape still answers what the generic path answers. Each
# loop runs long enough (> 256 iterations) to reach the kernel.

plan 8;

sub tok(Str:D $html) {
    my int $len = $html.chars;
    my sub scan(Int:D $from) {
        my int $probe = $from;
        $probe++ while $probe < $len;
        $probe
    }
    scan(0)
}
is tok('a' x 1000), 1000, 'a native int free variable bounds a while loop';
is-deeply (tok('a' x 300), tok('b' x 700), tok('')), (300, 700, 0),
    'each call reads its own activation';

sub boxed(Int $n) {
    my $limit = $n;
    my sub count() { my int $i = 0; $i++ while $i < $limit; $i }
    count()
}
is boxed(2000), 2000, 'an untyped Int free variable';

sub num-limit(Num $n) {
    my $limit = $n;
    my sub count() { my int $i = 0; $i++ while $i < $limit; $i }
    count()
}
is num-limit(500.5e0), 501, 'a Num free variable takes the generic path';

sub changes(Int $n) {
    my $limit = $n;
    my sub count() { my int $i = 0; $i++ while $i < $limit; $i }
    my $first = count();
    $limit = $n * 2;
    ($first, count())
}
is-deeply changes(400), (400, 800), 'a write between calls is seen by the next run';

sub param-free(Int $limit) {
    my sub count() { my int $i = 0; $i++ while $i < $limit; $i }
    count()
}
is param-free(1500), 1500, 'a read-only parameter as the free variable';

sub sum-to(int $n) {
    my int $step = 3;
    my sub go() {
        my int $i = 0;
        my int $s = 0;
        while $i < $n { $s = $s + $step; $i++ }
        $s
    }
    go()
}
is sum-to(1000), 3000, 'free variables in both the condition and the body';

sub in-for(Int $n) {
    my $limit = $n;
    my sub count() { my int $i = 0; $i++ while $i < $limit; $i }
    my @r;
    for 1..2 -> $limit { @r.push: count() }
    @r
}
is-deeply in-for(600), [600, 600], 'a same-named for parameter in the caller does not leak in';
