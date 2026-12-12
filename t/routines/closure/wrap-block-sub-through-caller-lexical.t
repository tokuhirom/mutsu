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

# Memoize's shape: a helper wraps the caller's sub by name with a cache, and
# counts the calls the wrapper lets through.
sub memoize-by-name(Str $name) {
    my %cache;
    CALLER::LEXICAL::{'&' ~ $name}.wrap(-> $v {
        %cache{$v}:exists ?? %cache{$v} !! (%cache{$v} = callsame)
    });
}
{
    my @seen;
    sub a($v) { ++@seen[$v]; $v }
    memoize-by-name('a');
    a(1) for ^3;
    is-deeply @seen, [Any, 1], 'the wrapped body ran once';
    is a(1), 1, 'and still answers';
}
