use Test;

# A block-scoped `sub` reached through `CALLER::LEXICAL::` is the routine
# itself: a `.wrap` through it is run by the next call of the name
# (Memoize's by-name `memoize('a')`, #21436).

plan 6;

sub wrap-by-name(Str $name) {
    CALLER::LEXICAL::{'&' ~ $name}.wrap(-> |c { 'w:' ~ callsame });
}

{
    sub b($x) { "orig$x" }
    wrap-by-name('b');
    is b(1), 'w:orig1', 'a call of the name runs the wrapper';
    ok &b.is-wrapped, 'the routine reports being wrapped';
}

sub outer {
    sub inner { 'i' }
    wrap-by-name('inner');
    inner();
}
is outer(), 'w:i', 'a routine-scoped sub wrapped through its caller';
is outer(), 'w:i', 'each entry wraps its own clone once';

# Memoize's shape: count the calls the wrapper lets through.
{
    my @seen;
    sub a($v) { ++@seen[$v]; $v }
    my %cache;
    CALLER::LEXICAL::<&a>.wrap(-> $v {
        %cache{$v}:exists ?? %cache{$v} !! (%cache{$v} = callsame)
    }) for 1;
    a(1) for ^3;
    is-deeply @seen, [Any, 1], 'the wrapped body ran once';
    is a(1), 1, 'and still answers';
}
