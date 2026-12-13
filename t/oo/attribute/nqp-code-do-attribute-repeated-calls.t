use v6;
use Test;
use nqp;

# A by-name call of a routine whose `Code.$!do` was rebound (upstream
# NativeCall's shape) keeps the code object it dispatches through instead
# of rebuilding it per call (#21074). Every later change to the routine's
# chain -- another `$!do` bind, a `.wrap`, an `.unwrap` -- must still be
# seen by the very next call.

plan 12;

{
    sub f($x) { "f$x" }
    my $first := -> |c { "one{c[0]}" };
    nqp::bindattr(&f, Code, '$!do', nqp::getattr($first, Code, '$!do'));
    my @seen = (^3).map({ f($_) });
    is-deeply @seen, ['one0', 'one1', 'one2'], 'repeated calls run the bound body';

    my $second := -> |c { "two{c[0]}" };
    nqp::bindattr(&f, Code, '$!do', nqp::getattr($second, Code, '$!do'));
    is f(3), 'two3', 'a second bind after repeated calls is seen at once';
    is f(4), 'two4', 'and keeps being seen';

    my $h = &f.wrap(-> |c { "<" ~ callsame() ~ ">" });
    is f(5), '<two5>', 'a wrap added after repeated calls is seen at once';
    is f(6), '<two6>', 'and on the call after it';

    &f.unwrap($h);
    is f(7), 'two7', 'an unwrap is seen at once';
}

{
    # The bound body is a closure over the routine object, as NativeCall's
    # `$replacement` is over `self`: its state lives on that object, so each
    # call sees what the previous one left.
    my $count = 0;
    sub g { "declared" }
    my $body := -> { ++$count };
    nqp::bindattr(&g, Code, '$!do', nqp::getattr($body, Code, '$!do'));
    g() for ^5;
    is $count, 5, 'every call reaches the bound closure';
    is g(), 6, 'the bound closure sees its captured state';
}

{
    # Called from different scopes, the routine still runs the bound body,
    # never the declared one with a caller's lexicals.
    sub h { "declared" }
    my $body := -> { "bound" };
    nqp::bindattr(&h, Code, '$!do', nqp::getattr($body, Code, '$!do'));
    sub caller-a { my $x = 1; h() }
    sub caller-b { my $y = 2; h() }
    is caller-a(), 'bound', 'a call from one routine runs the bound body';
    is caller-b(), 'bound', 'a call from another routine runs it too';
    is h(), 'bound', 'a call from the mainline runs it too';
}

{
    # A routine whose chain is an ordinary wrapper, not a `$!do` bind, still
    # reaches its declared body through `callsame`.
    sub k($x) { "k$x" }
    &k.wrap(-> |c { "[" ~ callsame() ~ "]" });
    is (^2).map({ k($_) }).join(','), '[k0],[k1]', 'a plain wrap reaches the declared body each call';
}
