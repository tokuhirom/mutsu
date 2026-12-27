use Test;

# Subscripts, hyper assignments and methods that change a container, and
# containers that hold themselves.

plan 39;

# A slice to the end of the array.
{
    my @a = 1..5;
    is-deeply @a[0..*]:delete, (1, 2, 3, 4, 5), '@a[0..*]:delete answers every element';
    is @a.elems, 0, '... and removes them';
}

# `classify-list` and `categorize-list` fill the hash itself.
{
    my %h;
    my %g := %h;
    my $r := %h.classify-list(* %% 2, 1..5);
    is-deeply %g{"True"}, [2, 4], 'a bound hash sees the classified values';
    ok $r =:= %h || $r === %h, 'the hash is the answer';
    my &f = { %h.categorize-list({ <a b> }, 1, 2) };
    f();
    is-deeply %h<a b>, ([1, 2], [1, 2]), 'inside a closure';
    my %o{Int};
    my %p := %o;
    %o.classify-list(* % 2, 1..5);
    is-deeply %p{1}, [1, 3, 5], 'an object hash';
    is-deeply %p.keyof, Int, '... keeps its key type';
    my class A { has %.h }
    my $a = A.new;
    $a.h.classify-list({ "q" }, 1, 2);
    is-deeply $a.h, { q => [1, 2] }, 'an attribute';
}

# `{*}:delete` of a QuantHash.
{
    my $b = <a a b>.BagHash;
    is-deeply ($b{*}:delete).sort.List, (1, 2), 'BagHash{*}:delete answers the weights';
    is $b.elems, 0, '... and removes them';
    my %s is SetHash = <a b>;
    is-deeply %s{*}:delete, (True, True), 'SetHash{*}:delete';
    is %s.elems, 0, '... removes them';
    my $m = (a => 1.5).MixHash;
    is-deeply $m{*}:delete, (1.5,), 'MixHash{*}:delete';
    is $m.elems, 0, '... removes them';
}

# A hyper assignment to the weights of a QuantHash.
{
    my %b is BagHash = <a a b>;
    %b »+=» 1;
    is-deeply %b.pairs.sort.List, (a => 3, b => 2), '%b »+=» 1';
    %b »=» 5;
    is-deeply %b.pairs.sort.List, (a => 5, b => 5), '%b »=» 5';
    %b »+=« { a => 1, c => 2 };
    is-deeply %b.pairs.sort.List, (a => 6, b => 5, c => 2), '%b »+=« %h';
    %b »-=» 5;
    is-deeply %b.pairs.sort.List, (a => 1,), 'a weight of 0 removes the element';
    my $b = <a a b>.BagHash;
    my $c = $b;
    $b »*=» 2;
    is-deeply $c.pairs.sort.List, (a => 4, b => 2), 'another holder sees the weights';
    my %s is SetHash = <a b>;
    %s »-=» 1;
    is %s.elems, 0, 'SetHash »-=» 1';
    my %t is BagHash = (1, 1, "x");
    %t »+=» 1;
    is-deeply %t.keys.sort.List, (1, "x"), 'the elements keep their types';
    throws-like { my $i = <a a>.Bag; $i »+=» 1 }, X::Assignment::RO, 'a Bag is immutable';
    throws-like { my $i = <a a>.Set; $i »+=» 1 }, X::Assignment::RO, 'a Set is immutable';
    throws-like { my %i is Map = a => 1; %i »+=» 1 }, X::Assignment::RO, 'a Map is immutable';
}

# The key type of an object hash holds for every adverb.
{
    my %o{Int} = 1 => 2;
    throws-like { %o<a>:kv }, X::TypeCheck::Binding::Parameter, ':kv checks the key type';
    throws-like { %o<a>:delete:p }, X::TypeCheck::Binding::Parameter, ':delete:p checks it';
    is-deeply %o{1}:kv, (1, 2), 'a key of the type is found';
    is-deeply %o{3}:kv, (), 'a missing one is left out';
}

# A step of an element before the first one.
{
    my @a = 1, 2;
    dies-ok { @a[*-9]++ }, '@a[*-9]++ dies';
    dies-ok { --@a[*-9] }, '--@a[*-9] dies';
    is-deeply @a, [1, 2], '... and changes nothing';
}

# Containers that hold themselves.
{
    my @c = 1, 2;
    @c[*] xx= 2;
    ok @c.raku.chars, 'an array of lists that hold themselves has a .raku';
    ok @c ~~ @c, '... matches itself';
    nok 1 ~~ @c, '... and not another value';
    my @s[2] = 1, 2;
    @s[*] xx= 2;
    ok (@s[0;*]).raku.chars, 'a shaped array';
}
{
    my @c = 1, 2;
    my %h = k => @c;
    @c[0] = %h;
    ok @c.Str.chars, 'an array and a hash that hold each other have a .Str';
    ok %h.Str.chars, '... the hash too';
    is-deeply @c cmp @c, Same, '... and are the Same as themselves';
    is-deeply %h cmp %h, Same, '... the hash too';
}
