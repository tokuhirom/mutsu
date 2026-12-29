# `%h{...}` as the last value of a block, and other places that ask for the
# element's container, over the kinds of hash and key.
use Test;

my %h = a => 1, b => 2, c => 3;
is-deeply <c a b>.map({ %h{$_} }).List, (3, 1, 2), 'string keys';
is-deeply <c a b>.sort({ %h{$_} }).List, <a b c>, 'as sort keys';
is-deeply <a z>.map({ %h{$_} }).List, (1, Any), 'a missing key';
is %h.elems, 3, 'which makes no entry';
$_++ for <a b>.map({ %h{$_} });
is-deeply %h, (my % = a => 2, b => 3, c => 3), 'the entries are containers';
my $made := { %h{$_} }('y');
$made = 7;
is %h<y>, 7, 'a missing one is made by a store';

my %n = 1 => 'x', 2 => 'y';
is-deeply (2, 1).map({ %n{$_} }).List, ('y', 'x'), 'integer keys';
is-deeply ('2', 1e0, 1.0, 1/2).map({ %n{$_} }).List, ('y', 'x', 'x', Any), 'other numbers';
is-deeply (<1>, <2>).map({ %n{$_} }).List, ('x', 'y'), 'allomorphs';

# Binds and rw routines.
{
    my %b = a => 1;
    my $x := %b<a>;
    $x = 5;
    is %b<a>, 5, 'a bind';
    my $y := %b<new>;
    nok %b<new>:exists, 'a bind of a missing key makes no entry';
    $y = 6;
    is %b<new>, 6, 'until it is written';
    sub entry($k) is rw { %b{$k} }
    entry('a') = 8;
    entry('q')++;
    is-deeply %b, (my % = a => 8, new => 6, q => 1), 'an rw routine';
    my $s = %b;
    is-deeply <a q>.map({ $s{$_} }).List, (8, 1), 'a hash in a scalar';
    $_ = 0 for <a>.map({ $s{$_} });
    is %b<a>, 0, 'and its containers';
    my $k = 'q';
    is { %b{$k} }(), 1, 'a key in a variable';
}

# Hashes that answer in their own way.
{
    my %o{Int} = 1 => 'one';
    is-deeply (1, 2).map({ %o{$_} }).List, ('one', Any), 'an object hash';
    throws-like { { %o{'a'} }() }, X::TypeCheck::Binding::Parameter, 'and a key of another type';
    my Int %t = a => 1;
    is-deeply <a b>.map({ %t{$_} }).List, (1, Int), 'a typed hash';
    throws-like { $_ = 'no' for <a>.map({ %t{$_} }) }, X::TypeCheck::Assignment, 'which checks a store';
    my %d is default(42) = a => 1;
    is-deeply <a b>.map({ %d{$_} }).List, (1, 42), 'a default';
    my %m := Map.new((a => 1));
    is-deeply <a b>.map({ %m{$_} }).List, (1, Nil), 'a Map';
    throws-like { $_ = 2 for <a>.map({ %m{$_} }) }, Exception, 'has no containers';
    sub named(*%o) { <a b>.map({ %o{$_} }).List }
    is-deeply named(a => 1), (1, Any), 'the hash of named arguments';
    my $bag = bag <a a b>;
    is-deeply <a z>.map({ $bag{$_} }).List, (2, 0), 'a Bag';
    class Own does Associative { method AT-KEY($k) { "own $k" } }
    my $own = Own.new;
    is-deeply <a b>.map({ $own{$_} }).List, ('own a', 'own b'), 'a class with AT-KEY';
    class Kin is Hash { method AT-KEY($k) { "kin $k" } }
    my $kin = Kin.new;
    is-deeply <a>.map({ $kin{$_} }).List, ('kin a',), 'a subclass of Hash';
}

# Keys that are no single string.
{
    my %k = a => 1, b => 2;
    is-deeply { %k{<a b>} }().List, (1, 2), 'a slice';
    is-deeply { %k{*} }().sort.List, (1, 2), 'every value';
    is-deeply { %k{'a' | 'b'} }().gist, 'any(1, 2)', 'a junction';
    class Named { method Str { 'b' } }
    is { %k{Named.new} }(), 2, 'an object by its Str';
}

# Values.
{
    my %v = list => [1, 2], hash => { x => 1 }, none => Nil;
    is-deeply <list hash none>.map({ %v{$_} }).List, ([1, 2], { x => 1 }, Any), 'containers as values';
    .push(3) for <list>.map({ %v{$_} });
    is-deeply %v<list>, [1, 2, 3], 'are the ones in the hash';
    my $p = 5;
    my %c; %c<a> := $p;
    $_ = 9 for <a>.map({ %c{$_} });
    is $p, 9, 'a bound entry';
}
done-testing;
