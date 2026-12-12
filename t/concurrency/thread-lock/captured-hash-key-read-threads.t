use Test;

# A captured hash's key read from threads, `%h{$k}` / `%h<k>`, reads its key
# in place (`KeyUpvalueAt`, #21212). Every key shape must still read exactly
# what the unfused `GetLocal`/`LoadConst` + `Index` would.

plan 9;

my %h = (^64).map({ "k$_" => $_ });

# A Str local key and a constant key, enough reads to earn a snapshot.
my @sums = await (^4).map: -> $w {
    start {
        my $s = 0;
        my $k = 'k7';
        for ^500 { $s += %h{$k}; $s += %h<k8> }
        $s
    }
}
is-deeply @sums, [7500 xx 4], 'Str local and constant keys read from four threads';

# An Int key is filed under its decimal text.
my %n = (^8).map({ $_ => $_ * 10 });
my @n = await (^2).map: { start { my $s = 0; my $i = 3; for ^200 { $s += %n{$i} }; $s } };
is-deeply @n, [6000, 6000], 'Int local key';

# A missing key is the hash's default, from the in-place and the general read.
my @miss = await (^2).map: { start { my $k = 'nope'; my @r; for ^50 { @r.push: %h{$k} }; @r.all ~~ Any } };
is-deeply @miss, [True, True], 'missing key reads Any';

my %d is default(42) = a => 1;
my @dm = await (^2).map: { start { my $k = 'zz'; my $s = 0; for ^50 { $s += %d{$k} }; $s } };
is-deeply @dm, [2100, 2100], 'missing key of an `is default` hash reads the default';

# A key local bound to another variable's container reads through it.
my $src = 'k9';
my @bound = await (^2).map: { start { my $k := $src; my $s = 0; for ^50 { $s += %h{$k} }; $s } };
is-deeply @bound, [450, 450], 'key local bound to a container';

# A write made after the snapshot is seen by the next read.
my %w = a => 1, b => 2;
my $p = Promise.new;
my $done = start {
    my $k = 'a';
    my $seen = 0;
    for ^200 { $seen += %w{$k} }
    await $p;
    %w{$k}
}
await start { 1 };
%w<a> = 100;
$p.keep;
is (await $done), 100, 'a write after the snapshot is read';

# A Pair-valued key and an object key take the general read.
my %o = (1 => 'one');
my @o = await (^2).map: { start { my $k = 1.0; my @r; for ^20 { @r.push: %o{$k} }; @r.unique.elems } };
is-deeply @o, [1, 1], 'a Rat key takes the general read';

# A user postcircumfix:<{ }> candidate outranks the core subscript.
{
    my class C is Hash { }
    multi sub postcircumfix:<{ }>(C $c, $k) { "user:$k" }
    my %c := C.new;
    %c<x> = 1;
    my @u = await (^2).map: { start { my $k = 'x'; my @r; for ^20 { @r.push: %c{$k} }; @r.unique.join } };
    is-deeply @u, ['user:x', 'user:x'], 'user postcircumfix:<{ }> candidate is called';
}

# Same reads on the main thread, no second mutator.
{
    my $k = 'k5';
    my $s = 0;
    $s += %h{$k} + %h<k6> for ^10;
    is $s, 110, 'single-threaded reads';
}
