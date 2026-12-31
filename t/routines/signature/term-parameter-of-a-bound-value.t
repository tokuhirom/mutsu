use Test;

# A `\h` parameter given an `@`/`%` variable names what the variable holds: a
# value it was bound to is not written to, a container takes the store itself.

plan 40;

sub store(\h)   { h = 5, 6 }
sub word(\h)    { h = "a" }
sub append(\h)  { h.append(5) }
sub concat(\h)  { h ~= "s" }
sub clear(\h)   { h = () }
sub bump(\h)    { h».++; h = () }
sub named(\h, :$n) { h = 5, 6 }

{
    my @v := 1..4;
    throws-like { store(@v) }, X::Assignment::RO, 'a store into a Range is refused';
    is-deeply @v, 1..4, '... and leaves it';
    throws-like { store((@v)) }, X::Assignment::RO, 'the same in parentheses';
    is-deeply @v, 1..4, '... and leaves it';
    throws-like { named(@v, :n) }, X::Assignment::RO, 'the same beside a named argument';
    is-deeply @v, 1..4, '... and leaves it';
    throws-like { append(@v) }, X::Immutable, '.append on a Range is refused';
    is-deeply @v, 1..4, '... and leaves it';
    throws-like { concat(@v) }, X::Assignment::RO, '~= on a Range is refused';
    is-deeply @v, 1..4, '... and leaves it';
}

for ^2 {
    my @v := 1..4;
    try store(@v);
    is-deeply @v, 1..4, "call $_ of one site";
}

{
    my @v := 1..^4;
    try store(@v);
    is-deeply @v, 1..^4, 'an open Range';
    my @w := 'a'..'c';
    try store(@w);
    is-deeply @w, 'a'..'c', 'a Range of strings';
}

{
    my %v is Set = 1, 2;
    throws-like { word(%v) }, X::Assignment::RO, 'a store into a Set is refused';
    is-deeply %v.keys.sort.List, (1, 2), '... and leaves it';
    is %v.^name, 'Set', '... a Set';
    my %b is Bag = 1, 2;
    try word(%b);
    is %b.^name, 'Bag', 'a Bag is left a Bag';
    is %b.total, 2, '... with its elements';
}

{
    my %v is SetHash = 1, 2;
    word(%v);
    is-deeply %v, SetHash.new('a'), 'a SetHash takes the list';
    %v<b> = True;
    is-deeply %v.keys.sort.List, <a b>, '... and is still the variable';
    my %b is BagHash = 1, 2;
    word(%b);
    is-deeply %b, BagHash.new('a'), 'a BagHash takes the list';
    my %m is MixHash = 1, 2;
    word(%m);
    is-deeply %m, MixHash.new('a'), 'a MixHash takes the list';
    my $s = SetHash.new(1);
    word($s);
    is-deeply $s, 'a', 'a scalar that holds one is assigned to itself';
}

{
    my int @v = 1, 2;
    store(@v);
    is-deeply @v.List, (5, 6), 'a store into a native array';
    is @v.^name, 'array[int]', '... which stays native';
    @v.push(7);
    is-deeply @v.List, (5, 6, 7), '... and is still the variable';
    clear(@v);
    is @v.elems, 0, 'an empty list empties it';
    @v = 1, 2;
    bump((@v));
    is @v.elems, 0, 'the same after a hyper operator, in parentheses';
    my str @s = 'x', 'y';
    word(@s);
    is-deeply @s.List, ('a',), 'a native string array';
    my num @n = 1e0;
    dies-ok { store(@n) }, 'an Int is refused by a native num array';
    my int @t = 1, 2;
    dies-ok { word(@t) }, 'a Str is refused by a native int array';
}

{
    my @v = 1, 2;
    store(@v);
    is-deeply @v, [5, 6], 'an Array takes the list';
    my %h = a => 1;
    clear(%h);
    is-deeply %h, {}, 'a Hash is emptied';
    my Int @i = 1, 2;
    store((@i));
    is-deeply @i.List, (5, 6), 'a typed Array';
    throws-like { word(@i) }, X::TypeCheck::Assignment, '... checks its elements';
    my @l := (1, 2, 3);
    try store(@l);
    is-deeply @l, (1, 2, 3), 'a List of values is left as it is';
}

# A built-in routine passed by name.
{
    sub by($a, $b, :&cmp) { cmp($a, $b) }
    my &c = &[cmp];
    is-deeply (^3).map({ by($_, 1, :cmp(&c)) }).List, (Less, Same, More), 'an operator by name';
    is-deeply (^3).map({ by($_, 1, :cmp(&infix:<+>)) }).List, (1, 2, 3), 'another at another site';
    is-deeply (&[-], &[*], { $^a ~ $^b }).map({ by(3, 2, cmp => $_) }).List, (1, 6, '32'),
        'operators and a block at one site';
}
