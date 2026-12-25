use Test;

# #22977: deep recursion through a method that runs as a planned call or a
# specialized body (ADR-22739) must not overflow the native stack. It either
# answers or raises the catchable ADR-0100 "Too deep recursion" error -- which
# one depends on the build's frame sizes, so each check accepts both.

plan 5;

class A {
    has $.k = 1;
    method f($n) { $n == 0 ?? 0 !! 1 + self.f($n - 1) }
    method a($n) { $n == 0 ?? 0 !! $!k + self.a($n - 1) }
    method !p($n) { $n == 0 ?? 0 !! 1 + self!p($n - 1) }
    method p($n) { self!p($n) }
    multi method m(0) { 0 }
    multi method m($n) { 1 + self.m($n - 1) }
}

sub answered-or-too-deep(&call, $expected) {
    my $r = try call();
    return $r == $expected if $r.defined;
    so $!.message ~~ /'Too deep recursion'/;
}

for <f a p m> -> $name {
    ok answered-or-too-deep({ A.new."$name"(1_000_000) }, 1_000_000),
        "deep recursion through method $name answers or raises a catchable error";
}

{
    my $code = 'class A { method f($n) { $n == 0 ?? 0 !! 1 + self.f($n - 1) } }; say A.f(1_000_000)';
    # One pipe for both streams: the backtrace can be larger than a pipe holds.
    my $proc = run $*EXECUTABLE, '-e', $code, :merge;
    my $out = $proc.out.slurp(:close);
    ok $out eq "1000000\n" || ($proc.exitcode == 1 && $out ~~ /'Too deep recursion'/),
        'uncaught, the program answers or dies with the error (no signal)';
}
