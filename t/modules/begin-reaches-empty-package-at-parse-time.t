use Test;

plan 8;

# An empty `package` or `module` composes when the parse closes it, so a
# later `BEGIN` runs at parse time and reaches it (ADR-20414): what it binds
# in the package's stash is what the program reads, and it sees the unit as
# the parse has made it so far.

my $u = 1;
package P { }
BEGIN P.WHO<seen> := $u.raku;
is P::seen, 'Any', 'the BEGIN ran at parse time, before the mainline';

module M { }
BEGIN M.WHO<$v> := 42;
is $M::v, 42, 'a module stash entry bound at BEGIN time is read back';
is M.^name, 'M', 'the module keeps its name';

my package L { }
BEGIN L.WHO<Foo> := 'foo';
is L::Foo, 'foo', 'a lexical package stash entry bound at BEGIN time';

{
    my package tmp { }
    BEGIN tmp.WHO<Foo> := 'first';
    is tmp::Foo, 'first', 'a lexical package of a block';
}
{
    my package tmp { }
    BEGIN tmp.WHO<Bar> := 'second';
    nok tmp.WHO<Foo>:exists, 'another declaration has a stash of its own';
    is tmp::Bar, 'second', 'and its own entry';
}

my @order;
package R { }
BEGIN { @order.push(R.^name) };
BEGIN { @order.push('later') };
is @order, <R later>, 'BEGINs after the package run in source order';

# vim: expandtab shiftwidth=4
