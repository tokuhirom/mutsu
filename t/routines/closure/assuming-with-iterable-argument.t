use Test;
use MONKEY-SEE-NO-EVAL;

# `&[~~].assuming` and iterable right sides.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 13;

sub shows(Str $code, Str $expected) {
    my $got = '';
    {
        my $*OUT = class {
            method print(*@a) { $got ~= @a.join; True }
            method say(*@a) { $got ~= @a.map(*.gist).join ~ "\n"; True }
            method flush { True }
        }
        try EVAL $code;
        $got ~= 'ERR ' ~ $!.message.lines[0] if $!;
    }
    is $got, $expected, $code.trim;
}

shows Q:to/CODE/, "True\nFalse\nTrue\nTrue\nFalse\n";
    my class R { has Sub $.op is default(&[eqv]); has $.rhs is required; has $!c = $!op.assuming(*, $!rhs); method c($g) { $!c($g) } }; say R.new(op => &[~~], rhs => 1..10).c(5); say R.new(op => &[~~], rhs => 1..10).c(12); say R.new(op => &[!~~], rhs => 1..10).c(12); say R.new(op => &[>], rhs => 10).c(12); say R.new(rhs => 10).c(12)
    CODE

shows Q:to/CODE/, "True\n";
    my class R { has Sub $.op; has $.rhs is required; has $!c = $!op.assuming(*, $!rhs); method c($g) { $!c($g) } }; say R.new(op => &[~~], rhs => 1..10).c(5)
    CODE

shows Q:to/CODE/, "True\n";
    my class R { has $.rhs is required; method c($g) { &[~~].assuming(*, $!rhs)($g) } }; say R.new(rhs => 1..10).c(5)
    CODE

shows Q:to/CODE/, "True\n";
    my $r = 1..10; say &[~~].assuming(*, $r)(5)
    CODE

shows Q:to/CODE/, "True\nTrue\n";
    my $z = $(1..10); say &[~~].assuming(*, $z)(5); say 5 ~~ $z
    CODE

shows Q:to/CODE/, "True\nTrue\nTrue\nTrue\nTrue\n";
    my $r = 1..10; say &infix:<~~>(5, $r); say &infix:<~~>(5, 1..10); say &infix:<~~>(|(5, $r)); my $c = \(5, $r); say &infix:<~~>(|$c); say infix:<~~>(5, $r)
    CODE

shows Q:to/CODE/, "6..15\nMore\nFalse\nFalse\n";
    my $r = 1..10; say &[+].assuming(*, $r)(5); say &[cmp].assuming(*, $r)(5); say &[!~~].assuming(*, $r)(5); say &[before].assuming(*, $r)(5)
    CODE

shows Q:to/CODE/, "｢a｣\nTrue\nTrue\nTrue\n";
    my $r = /a/; say &[~~].assuming(*, $r)("cat"); my $t = Int; say &[~~].assuming(*, $t)(5); my $h = {a => 1}; say &[~~].assuming(*, $h)("a"); my $j = any(1,2); say &[~~].assuming(*, $j)(2)
    CODE

shows Q:to/CODE/, "3\n1\n1\n1\n";
    my class It does Iterable { method iterator { (1,2,3).iterator } }; my class H { has $.i = It.new; method j { $!i }; method k is rw { $!i }; method l { return $!i } }; my @a = H.new.i; say @a.elems; @a = H.new.j; say @a.elems; @a = H.new.k; say @a.elems; @a = H.new.l; say @a.elems
    CODE

shows Q:to/CODE/, "1\n3\n1\n3\n3\n";
    my class It does Iterable { method iterator { (1,2,3).iterator } }; sub f($x) { $x }; my @a = f(It.new); say @a.elems; sub g(\x) { x }; @a = g(It.new); say @a.elems; sub h($x) { return $x }; @a = h(It.new); say @a.elems; sub i { my $x := It.new; $x }; @a = i(); say @a.elems; sub j { It.new }; @a = j; say @a.elems
    CODE

shows Q:to/CODE/, "1\n1\n1\n1\n1\n1\n";
    my class It does Iterable { method iterator { (1,2,3).iterator } }; my &f = { my $x = It.new; $x }; my @a = f(); say @a.elems; @a = do { my $x = It.new; $x }; say @a.elems; my $y = It.new; @a = (1 ?? $y !! 2); say @a.elems; @a = $y || 3; say @a.elems; @a = ($y); say @a.elems; @a = $y // 3; say @a.elems
    CODE

shows Q:to/CODE/, "1\n1\n1\n3\n1\n";
    my class It does Iterable { method iterator { (1,2,3).iterator } }; my %h = a => It.new; my @a = %h<a>; say @a.elems; my @l = It.new,; say @l.elems; @a = @l[0]; say @a.elems; @a = (It.new, 1)[0]; say @a.elems; @a = %h.values; say @a.elems
    CODE

shows Q:to/CODE/, "True\nTrue\nTrue\nTrue\n";
    my $j = any(1,2); say &[~~](2,$j); my $f = &[~~].assuming(*, $j); say $f(2); say &[~~].assuming(2)($j); say &[~~].assuming(*, 1|2)(2)
    CODE
