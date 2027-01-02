use Test;
# A `do given` whose clauses end in a call, run often enough to be compiled.
plan 30;

my $log = 0;
sub named(:$a, :$b = 1) { $log++; $a * 10 + $b }
sub pos($a, $b) { $log++; $a + $b }
multi m(Int $x, :$k) { "i$x$k" }
multi m(Str $x, :$k) { "s$x$k" }
class C { method go($x) { $x * 2 }; method nm(:$x) { $x * 3 } }
my $c = C.new;

sub every(&f, $n = 2500) { my $r; $r = f() for ^$n; $r }

sub with-named($x, $y) {
    do given $x {
        when Str { named(a => 1, b => $y) }
        when Int { named(a => $x, :b($y)) }
        default  { die "no $x.raku()" }
    }
}
$log = 0;
is every({ with-named(3, 4) }), 34, 'a call with named arguments';
is $log, 2500, 'each call ran once';
is every({ with-named('q', 4) }), 14, 'the first clause';
dies-ok { with-named(1.5, 4) }, 'the default clause dies';
is with-named(3, 5), 35, 'and the next call answers';

sub with-die($x) {
    do given $x {
        when Int { pos($x, 1) }
        default { die 'neither' }
    }
}
is every({ with-die(1) }), 2, 'a positional call';
is every({ my $e = ''; { with-die('a'); CATCH { default { $e = .message } } }; $e }, 2000), 'neither', 'die, often';

sub with-multi($x, $k) {
    my $r = do given $x {
        when Int { m($x, :$k) }
        when Str { m($x, :$k) }
        default { 'other' }
    }
    "<$r>"
}
is every({ with-multi(1, 2) ~ with-multi('a', 3) ~ with-multi(1.5, 1) }), '<i12><sa3><other>', 'a multi, and a value after the ladder';

sub with-method($o, $x) {
    1 + do given $x {
        when Int { $o.go($x) }
        when Str { $o.nm(x => 2) }
        default { 0 }
    }
}
is every({ with-method($c, 4) ~ ' ' ~ with-method($c, 'a') ~ ' ' ~ with-method($c, 0.5) }), '9 7 1', 'methods, a value below the ladder';

sub goes-on { proceed }
sub ends { succeed 'ended' }
sub with-proceed($x) {
    my $r = do given $x {
        when Int { goes-on() }
        when Any { pos($x, 100) }
        default { 'd' }
    }
    "[$r]"
}
is every({ with-proceed(2) ~ with-proceed(3.5) }), '[102][103.5]', 'proceed of a callee';
sub with-last-proceed($x) {
    my $r = do given $x {
        when Str { 's' }
        when Int { goes-on() }
        default { pos(1, 1) }
    }
    "[$r]"
}
is every({ with-last-proceed(2) ~ with-last-proceed('a') }), '[2][s]', 'proceed into the default';
sub with-succeed($x) {
    my $r = do given $x {
        when Int { ends() }
        default { 'd' }
    }
    "[$r]"
}
is every({ with-succeed(2) ~ with-succeed('a') }), '[ended][d]', 'succeed of a callee';

sub bump($v is rw) { $v++; $v * 1 }
sub with-rw($x is copy) {
    my $r = do given $x {
        when Int { bump($x) }
        default { 0 }
    }
    "$r/$x"
}
is every({ with-rw(4) }), '5/5', 'the topic variable, written by the callee';
sub with-other-rw($x) {
    my $n = 10;
    my $r = do given $x {
        when Int { bump($n) }
        default { 0 }
    }
    "$r/$n"
}
is every({ with-other-rw(4) }), '11/11', 'another variable, written by the callee';
sub with-store($x) {
    my $n = 0;
    my $r = do given $x {
        when Int { $n = 7 }
        when Str { pos(1, 2) }
        default { 0 }
    }
    "$r/$n"
}
is every({ with-store(4) ~ ' ' ~ with-store('a') }), '7/7 3/0', 'a store beside a call';

sub with-loop(@l) {
    my $sum = 0;
    for @l -> $x {
        $sum += do given $x {
            when Int { pos($x, 1) }
            when Str { named(a => 1) }
            default { 100 }
        }
    }
    $sum
}
is every({ with-loop([1, 'a', 2.5, 3]) }, 400), 2 + 11 + 100 + 4, 'in a loop';
sub two($x, $y) {
    my $a = do given $x { when Int { pos($x, 1) }; default { pos(0, 0) } }
    my $b = do given $y { when Int { pos($y, 2) }; default { goes-on-not() } }
    "$a $b"
}
sub goes-on-not { 'n' }
is every({ two(1, 2) ~ ' ' ~ two('a', 'b') }), '2 4 0 n', 'two in one body';
sub inner-given($x, $y) {
    do given $x {
        when Int { two($x, $y) }
        default { do given $y { when Int { pos($y, 3) }; default { 'z' } } }
    }
}
is every({ inner-given(1, 2) ~ ' ' ~ inner-given('a', 2) ~ ' ' ~ inner-given('a', 'b') }), '2 4 5 z', 'one inside another';

sub rec($n) {
    do given $n {
        when Str { 0 }
        when Int { $n ?? pos(1, rec2($n - 1)) !! 0 }
        default { -1 }
    }
}
sub rec2($n) {
    do given $n { when Str { 'x' }; when Int { rec($n) }; default { 0 } }
}
is every({ rec(5) }, 600), 5, 'recursion';

sub topic-arg($x) {
    do given $x { when Int { pos($_, 1) }; default { 'd' } }
}
is every({ topic-arg(6) }), 7, 'the topic as an argument';
sub sees-caller { CALLERS::('$_') }
sub shows-topic($x) {
    do given $x { when Int { sees-caller() }; default { 'd' } }
}
is every({ shows-topic(8) }), 8, 'the callee reads the topic by name';
sub returns($x) {
    my $r = do given $x { when Int { return pos($x, 1) }; default { pos(0, 5) } }
    "after $r"
}
is every({ returns(1) ~ ' ' ~ returns('a') }), '2 after 5', 'return in a clause';
sub fails-in($x) { die "in $x" }
sub callee-dies($x) {
    do given $x { when Int { fails-in($x) }; default { 0 } }
}
is every({ my $e; { callee-dies(3); CATCH { default { $e = .message } } }; $e }, 2000), 'in 3', 'the callee dies';
is every({ my $r = try { callee-dies(3) } // 'undef'; $r ~ callee-dies('a') }, 2000), 'undef0', 'under try';

# A clause only the interpreter runs, beside ones the compiled body takes.
sub with-message($x) {
    do given $x {
        when Int { pos($x, 1) }
        when Str { my @a = $x.comb; @a.reverse.join }
        default { die "not $x.raku(), please" }
    }
}
is every({ with-message(1) }), 2, 'the clauses beside a message';
is every({ with-message(1) ~ with-message('abc') }), '2cba', 'a clause of statements';
is (try with-message(1.5)) // $!.message, 'not 1.5, please', 'the message';
sub with-choice($x, $y) {
    my $r = do given $x {
        when Int { $y ?? pos($x, 1) !! named(a => $x) }
        when Str { $y ?? 'yes' !! m($x, k => 1) }
        default { $y }
    }
    "$r."
}
$log = 0;
is every({ with-choice(1, True) ~ with-choice(1, False) ~ with-choice('a', True) ~ with-choice('a', False) }),
    '2.11.yes.sa1.', 'a call on each side of a choice';
is $log, 5000, 'each of them ran once';
sub in-a-loop(@l) {
    my @out;
    for @l -> $x {
        given $x {
            when Int { @out.push: $x }
            when 'b' { @out.push: 'B' }
            default { @out.push: "<$x>" }
        }
    }
    @out.join(',')
}
is every({ in-a-loop((1, 'b', 2.5, 3)) }, 400), '1,B,<2.5>,3', 'clauses of statements in a loop';
