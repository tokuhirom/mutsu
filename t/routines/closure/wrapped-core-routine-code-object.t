use v6;
use Test;

# A wrapped core routine runs its wrappers however it is called: by name,
# through `&name`, or through a variable that holds it.

plan 25;

{
    my &before = &uc;
    my $handle = &uc.wrap(sub ($x) { callsame() ~ '!' });
    my &k = &uc;
    is uc('a'), 'A!', 'a call by name';
    is (&uc)('a'), 'A!', 'a call of the code object';
    is &uc('a'), 'A!', '&uc(...)';
    is k('a'), 'A!', 'a variable that holds it';
    is before('a'), 'A!', '... from before the wrap';
    is-deeply <a b>.map(&uc).List, ('A!', 'B!'), 'as a mapper';
    my %d = u => &uc;
    is %d<u>('a'), 'A!', 'from a hash';
    sub call(&g) { g('a') }
    is call(&uc), 'A!', 'as an argument';
    is (await start (&uc)('a')), 'A!', 'on another thread';
    {
        my sub uc($x) { "mine$x" }
        is uc('a'), 'minea', 'a routine of the program under that name is not wrapped';
        is (&uc)('a'), 'minea', '... nor is its code object';
        is (&CORE::uc)('a'), 'A!', '... and the core one still is';
    }
    &uc.unwrap($handle);
    is k('a'), 'A', 'without the wrapper after .unwrap';
    is (&uc)('a'), 'A', '... through the code object too';
}
{
    my &w = &lc;
    my $handle = &w.wrap(sub ($x) { 'w' ~ callsame() });
    is lc('A'), 'wa', 'wrapped through a variable, called by name';
    is (&lc)('A'), 'wa', '... and through the code object';
    $handle.restore;
    is (&lc)('A'), 'a', '... until .restore';
}
{
    my $inner = &sqrt.wrap(sub ($x) { callwith($x * 4) });
    my $outer = &sqrt.wrap(sub ($x) { '[' ~ callsame() ~ ']' });
    is (&sqrt)(9), '[6]', 'two wrappers';
    &sqrt.unwrap($outer);
    is (&sqrt)(9), 6, '... one of them removed';
    &sqrt.unwrap($inner);
}
{
    my $handle = &infix:<+>.wrap(sub ($a, $b) { callsame() * 10 });
    my &p = &infix:<+>;
    my @seen = p(1, 2), (&infix:<+>)(1, 2), (1, 2, 3).reduce(&infix:<+>);
    &infix:<+>.unwrap($handle);
    is-deeply @seen, [30, 30, 330], 'an operator';
    is p(1, 2), 3, '... unwrapped';
}
{
    my $handle = &max.wrap(sub (|c) { callsame() + 1 });
    my @seen = (&max)(1, 2), &max(5, 6);
    &max.unwrap($handle);
    is-deeply @seen, [3, 7], 'a routine with a slurpy';
}
{
    my $handle = &join.wrap(sub (|c) { '<' ~ callsame() ~ '>' });
    my &j = &join;
    my $seen = j('-', 1, 2);
    &join.unwrap($handle);
    is $seen, '<1-2>', 'a wrapper that takes a capture';
    is j('-', 1, 2), '1-2', '... unwrapped';
}
{
    my @seen;
    my $handle = &uc.wrap(sub ($x) { @seen.push($x); nextsame });
    <c d>.sort(&uc);
    (&lc o &uc)('e');
    &uc.unwrap($handle);
    is-deeply @seen.sort.List, <c d e>, 'a wrapper that defers, from .sort and a composition';
}
