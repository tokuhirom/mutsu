# `try { ... }`, `$!` and a `with` that never uses its topic, in compiled
# method bodies (ADR-22739 S3). Each method runs often enough to be compiled
# before the call that is looked at. No `use Test`: it would keep some call
# forms out of the tier.

my $planned = 0;
sub is-eq($got, $want, $name) {
    $planned++;
    my $ok = $got.raku eq $want.raku;
    say ($ok ?? "ok" !! "not ok"), " $planned - $name";
    say "# got $got.raku(), expected $want.raku()" unless $ok;
}
sub warm(&f) { f() for ^400 }

class X::Mine is Exception { has $.n; method message { "mine $!n" } }

class Callee {
    has $.calls is rw = 0;
    method ok($x) { $!calls++; $x * 2 }
    method dies($x) { $!calls++; die X::Mine.new(n => $x) if $x > 2; $x }
    method fails($x) { $!calls++; fail "soft $x" if $x > 2; $x }
    method nested($x) { my $v; try { $v = self.dies($x) }; $! ?? "inner" !! $v }
    method lasts($x) { last if $x > 2; $x }
}

class C {
    has $.o = Callee.new;
    has $.seen is rw;

    method value($x) { my $v; try { $v = $!o.ok($x) }; $! ?? "err" !! $v }
    method dying($x) { my $v = "unset"; try { $v = $!o.dies($x) }; $! ?? "$v/$!.message()" !! $v }
    method failing($x) { my $v = "unset"; try { $v = $!o.fails($x) }; $! ?? "$v/$!.message()" !! $v }
    method tail($x) { my $v = try { $!o.dies($x) }; $v // "none" }
    method nested($x) { my $v; try { $v = $!o.nested($x) }; $! ?? "outer" !! $v }
    method twice($x) {
        my $v = 0;
        try { $v = $!o.dies($x) }
        my $first = $!.defined;
        try { $v = $!o.ok(1) }
        my $second = $!.defined;
        "$first $second $v"
    }
    method before($x) { my $a = $!.defined; try { $!o.dies($x) }; my $b = $!.defined; "$a $b" }
    method stores($x) { $!seen = $x; try { $!o.dies($x) }; $!seen = $!seen + 1; $!seen }
    # An op inside the region that the tier leaves to the frame.
    method stops($x) { my $v; try { $v = $!o.ok($x); $v = $v.fmt("%03d") ~ $!o.dies($x) }; $! ?? "e$v" !! $v }
    method class-of($x) { try { $!o.dies($x) }; $!.^name }
    method lasting($x) { try { $!o.lasts($x) }; "after" }
}

my $c = C.new;
warm { $c.value(1); $c.dying(1); $c.failing(1); $c.tail(1); $c.nested(1); $c.twice(1);
       $c.before(1); $c.stores(1); $c.stops(1); $c.class-of(1); $c.lasting(1) };

is-eq $c.value(4), 8, 'a try that succeeds stores its value';
is-eq $c.dying(1), 1, 'a callee that does not die';
is-eq $c.dying(5), "unset/mine 5", 'an exception is caught and is in $!';
is-eq $c.dying(1), 1, 'and $! is unset in the next call';
is-eq $c.failing(5), "unset/soft 5", 'a Failure a call returns is thrown in a try';
is-eq $c.failing(2), 2, 'and a plain value is not';
is-eq $c.tail(5), "none", 'a try that dies answers Nil';
is-eq $c.tail(2), 2, 'a try answers its value';
is-eq $c.nested(5), "inner", 'an inner routine\'s $! is its own';
is-eq $c.twice(5), "True False 2", 'a later try that succeeds unsets $!';
is-eq $c.twice(1), "False False 2", 'two that succeed';
is-eq $c.before(5), "False True", '$! before the first try is Nil';
is-eq $c.stores(5), 6, 'attribute stores around a try that dies';
is-eq $c.stops(5), "e10", 'a store before the error stays';
is-eq $c.stops(2), "0042", 'a region the frame finishes';
is-eq $c.class-of(5), "X::Mine", 'the exception keeps its type';
is-eq $c.class-of(1), "Nil", 'and is Nil without one';

my @seen;
for 1..5 -> $i { @seen.push($i); $c.lasting($i) }
is-eq @seen.elems, 3, 'a last raised in a callee passes the try';

# The caller's own $! is not touched by a callee's try.
sub caller-error($x) { try { die "mine" }; $c.dying($x); $!.message }
is-eq caller-error(5), "mine", 'a callee\'s try leaves the caller\'s $! alone';
is-eq caller-error(1), "mine", 'also when it succeeds';

my $calls = $c.o.calls;
$c.stops(5);
is-eq $c.o.calls - $calls, 2, 'nothing in a region runs twice';

# A die at the last iteration of warm code, many times in a row.
my $caught = 0;
$caught++ if $c.dying(5).starts-with("unset") for ^200;
is-eq $caught, 200, 'every one of many errors is caught';

class W {
    has $.o; has @.f = 3, 4;
    method plain($x) { my $j = 1; with $!o { my %r = a => $x; $j = %r<a> } ; $j }
    method branch($x) { my $j = 1; with $!o { $j = $x } else { $j = "none" }; $j }
    method value($x) { with $!o { $x + 1 } else { 0 } }
    method outer-topic($x) { my @r; for 1, 2 { with $!o { @r.push($x) }; @r.push($_) }; @r.join(",") }
    method uses($x) { my $j; with $!o { $j = .ok($x) }; $j }
}
my $w = W.new(o => Callee.new);
my $n = W.new;
warm { .plain(1), .branch(1), .value(1), .outer-topic(1) for $w, $n; $w.uses(1) };
is-eq $w.plain(7), 7, 'with an attribute, block run';
is-eq $n.plain(7), 1, 'with an undefined attribute, block skipped';
is-eq $w.branch(7), 7, 'with ... else, defined';
is-eq $n.branch(7), "none", 'with ... else, undefined';
is-eq $w.value(7), 8, 'the value of a with block';
is-eq $n.value(7), 0, 'the value of its else';
is-eq $w.outer-topic(7), "7,1,7,2", 'the outer topic is there after the with';
is-eq $w.uses(7), 14, 'a with block that uses its topic';

say "1..$planned";
