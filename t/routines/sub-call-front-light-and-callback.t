use Test;

# The plain call front (`vm_plain_call_front`) also runs a routine through its
# light bind, and a routine a callback or `MAIN` calls, whose body the
# name-keyed cache owns. Whatever changes between two calls of one site must
# still be seen by the second.

plan 20;

sub is-space(Str $c) { $c eq ' ' || $c eq "\t" }
sub append($s) { $s ~ '!' }
sub rw-bump($x is rw) { $x = $x ~ 'x' }
sub raw-bump(\x) { x = x ~ 'y' }
sub push-to(@a, $v) { @a.push: $v; @a.elems }
sub opt($a, $b = $a ~ '?') { "$a$b" }
sub typed(Int $n) { "<$n>" }
sub which-type($x) { $x.^name ~ '' }

class Point { has $.x }
sub point-x(Point $p) { "x{$p.x}" }

sub in-routine(&code) { code() }

is in-routine({ my $n = 0; for ^40 { $n++ if is-space($_ %% 2 ?? ' ' !! 'a') }; $n }), 20,
    'a predicate called from a closure';
is in-routine({ my $r = ''; $r = append($_) for ^40; $r }), '39!', 'and one that builds a string';
is in-routine({ my $v = ''; rw-bump($v) for ^20; $v.chars }), 20, 'an is rw parameter';
is in-routine({ my $v = ''; raw-bump($v) for ^20; $v.chars }), 20, 'a sigilless parameter';
is in-routine({ my @a; my $r; $r = push-to(@a, $_) for ^20; "$r {@a.elems}" }), '20 20', 'an array parameter';
is in-routine({ my @r; for ^12 { @r.push: $_ %% 3 ?? opt($_) !! opt($_, '-') }; @r.head(4).join(' ') }),
    '00? 1- 2- 33?', 'one site with and without the optional argument';

is in-routine({
    my $died = 0;
    my $ok = 0;
    for ^30 -> $i {
        my $arg = $i %% 5 ?? 'str' !! $i;
        try { typed($arg); $ok++; CATCH { default { $died++ } } }
    }
    "$ok $died"
}), '24 6', 'a wrong type dies, every time';

is in-routine({ my @p = (Point.new(x => $_) for ^10); my $s = ''; $s ~= point-x($_) for @p; $s }),
    (^10).map({ "x$_" }).join, 'a parameter of a user type';

is in-routine({
    my @args = 1, 'a', 2.5, (x => 1), [1], Int;
    my @r;
    for ^3 { @r = @args.map({ which-type($_) }) }
    @r.join(' ')
}), 'Int Str Rat Pair Array Int', 'arguments of every kind from one site';

is in-routine({ my @r; @r.push: so is-space($_ == 3 ?? any('a', ' ') !! 'a') for ^5; @r.grep(*.so).elems }), 1,
    'a junction threads';

is in-routine({
    my @r;
    @r.push: append('a') for ^10;
    my $h = &append.wrap(-> $s { '[' ~ callsame() ~ ']' });
    @r.push: append('a') for ^2;
    $h.restore;
    @r.push: append('a');
    @r.tail(4).join(' ')
}), 'a! [a!] [a!] a!', 'a wrap between two calls, and its end';

{
    my $calls = 0;
    sub wraps-itself($s) {
        $calls++;
        &wraps-itself.wrap(-> $x { 'w' ~ callsame() }) if $calls == 15;
        $s ~ '.'
    }
    my @r = in-routine({ my @l; @l.push: wraps-itself('a') for ^17; @l });
    is @r.tail(3).join(' '), 'a. wa. wa.', 'a routine that wraps itself while it runs';
}

sub outer-one() {
    my sub helper($s) { "one $s" }
    in-routine({ my $r; $r = helper($_) for ^20; $r })
}
sub outer-two() {
    my sub helper($s) { "two $s" }
    in-routine({ my $r; $r = helper($_) for ^20; $r })
}
is (outer-one(), outer-two(), outer-one()).join(', '), 'one 19, two 19, one 19',
    'two my subs of one name do not mix';

sub shadowed($s) { "outer $s" }
sub takes-code(&shadowed) { my $r; $r = shadowed($_) for ^20; $r }
is takes-code(-> $s { "param $s" }), 'param 19', 'a & parameter hides the sub';
is in-routine({ my $r; $r = shadowed($_) for ^20; $r }), 'outer 19', 'the sub itself';
is takes-code(-> $s { "again $s" }), 'again 19', 'and the parameter again';

sub self-call($n) { $n == 0 ?? '' !! 'r' ~ self-call($n - 1) }
is in-routine({ my $r; $r = self-call(8) for ^10; $r }), 'r' x 8, 'recursion';

sub early($s) { return 'neg' if $s < 0; $s ~ '' }
is in-routine({ my @r; @r.push: early($_ - 2) for ^5; @r.join(' ') }), 'neg neg 0 1 2', 'return';

{
    my @got = await (^4).map: -> $k { start { my $r = ''; $r = append($k) for ^50; $r } };
    is @got.join(' '), '0! 1! 2! 3!', 'several threads';
}

{
    my $out = '';
    my $caught = '';
    my sub note-line($s) { die $s if $s eq 'x7'; $s ~ '' }
    in-routine({ for ^10 { $out = note-line("x$_"); CATCH { default { $caught ~= .message } } } });
    is "$out $caught", 'x9 x7', 'an exception leaves the call';
}
