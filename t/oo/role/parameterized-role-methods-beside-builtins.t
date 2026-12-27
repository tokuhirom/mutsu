use Test;

# A method of a parameterized role comes before the built-in method of that
# name, on the role with its arguments as on the bare role (#25121).

plan 26;

role Shelf[$n] {
    method keys      { "keys $n" }
    method values    { "values $n" }
    method kv        { "kv $n" }
    method pairs     { "pairs $n" }
    method antipairs { "antipairs $n" }
    method invert    { "invert $n" }
    method sum       { "sum $n" }
    method elems     { "elems $n" }
    method list      { "list $n" }
}

for <keys values kv pairs antipairs invert sum elems list> -> $name {
    is Shelf[5]."$name"(), "$name 5", "Shelf[5].$name";
}

is Shelf[5].keys, 'keys 5', 'a call by its written name';
is Shelf[5].sum, 'sum 5', 'and of another method';

my $shelf = Shelf[6];
is $shelf.keys, 'keys 6', 'through a variable';
is $shelf.keys, 'keys 6', 'and again';
is $shelf.elems, 'elems 6', 'elems through a variable';

role Typed[::T] { method values { T.^name } }
is Typed[Int].values, 'Int', 'a role over a type';
is Typed[Str].values, 'Str', 'and over another type';

role Plain { method keys { 'plain' } }
is Plain.keys, 'plain', 'a role without parameters';

role Empty[$n] { }
for <keys values kv pairs antipairs invert> -> $name {
    is-deeply Empty[5]."$name"().elems, 0, "a role without the method has no $name";
}

class Own { method keys { 'own' } }
is Own.keys, 'own', 'a class with the method';
is-deeply Int.keys.elems, 0, 'a type without it has no keys';

enum Fruit <apple pear>;
is Fruit.keys.sort, <apple pear>, 'an enumeration lists its names';
