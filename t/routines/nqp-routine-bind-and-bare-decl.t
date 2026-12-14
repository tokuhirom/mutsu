use Test;
use nqp;

# TRIR (the typed routine tier) compiles a routine on its second call, so
# every routine below runs several times: the first call is untyped and the
# rest take the typed tier when it accepts the routine.

plan 9;

sub bare-decl(int $n) {
    my int $i = 0;
    my $s;
    nqp::while(nqp::islt_i($i, $n), $i = nqp::add_i($i, 1));
    ($i, $s.raku)
}
is-deeply (bare-decl(3) xx 3).List, ((3, 'Any') xx 3).List, 'my $s; with no initializer holds Any';

sub bare-decl-assigned(int $n) {
    my $s;
    my $was = $s.raku;
    $s = $n;
    ($was, $s)
}
is-deeply (bare-decl-assigned(4) xx 3).List, (('Any', 4) xx 3).List, 'my $s; then an assignment';

sub bind-param(int $n) { my int $i = 0; my $s = 0; $s := $n; $s }
is-deeply (bind-param(3) xx 3).List, (3 xx 3).List, '$s := $param binds the value';

sub bind-literal() { my $s = 1; $s := 42; $s }
is-deeply (bind-literal() xx 3).List, (42 xx 3).List, '$s := literal';

sub bind-nqp(int $n) { my $s = 0; $s := nqp::add_i($n, 1); $s + 1 }
is-deeply (bind-nqp(3) xx 3).List, (5 xx 3).List, '$s := nqp op result';

sub bind-expr-value(int $n) { my $s = 0; my $t := ($s := nqp::mul_i($n, 2)); $t }
is-deeply (bind-expr-value(5) xx 3).List, (10 xx 3).List, 'a bind expression yields the bound value';

sub bind-then-assign(int $n) {
    my $s = 0;
    $s := $n;
    my $r = 'lived';
    try { $s = 5; CATCH { default { $r = 'died' } } }
    ($r, $s)
}
is-deeply (bind-then-assign(3) xx 3).List, (('died', 3) xx 3).List,
    'assigning to a scalar bound to a value dies';

sub bind-native-var(int $n) {
    my int $i = 0;
    my $s = 0;
    nqp::while(nqp::islt_i($i, $n), nqp::stmts(($s := $i), ($i = nqp::add_i($i, 1))));
    $s
}
is-deeply (bind-native-var(3) xx 3).List, (3 xx 3).List,
    'binding to a native variable aliases it';

sub bind-in-loop(int $n) {
    my int $i = 0;
    my $out = 0;
    while $i < $n {
        my $s = 0;
        $s := nqp::add_i($i, 10);
        $out = $out + $s;
        $i = $i + 1;
    }
    $out
}
is-deeply (bind-in-loop(3) xx 3).List, (33 xx 3).List, 'a fresh my rebound inside a loop';
