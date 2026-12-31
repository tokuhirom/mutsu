use Test;

# A `&` parameter or a `my &name` hides an imported routine of its name, also
# when the first call of the name in the program is made under it.

sub in-map(&ok) { (1, 2).map({ ok($_) }).join }
sub in-gather(&nok) { gather { take nok(1) } }
sub in-eval(&flunk) { EVAL 'flunk(1)' }
sub in-class(&unlike) { my class C { method m { unlike(1) } }; C.m }
sub in-attribute(&isnt) { my class C { has $.x = isnt(1) }; C.new.x }
sub as-value(&pass) { (1,).map({ &pass }).head.(1) }
sub in-closure(&skip) { (1,).map({ my $c = { skip(1) }; $c() }).join }
sub declared { my &diag = { "own $_" }; (1,).map({ diag(1) }).join }

my @got =
    in-map({ "map $_ " }),
    in-gather({ "gather" }).join,
    in-eval({ "eval" }),
    in-class({ "class" }),
    in-attribute({ "attribute" }),
    as-value({ "value" }),
    in-closure({ "closure" }),
    declared();

{
    sub in-map(&ok) { (1,).map({ ok(1) }).join }
    @got.push: in-map({ 'mixed ' ~ $_ } but True);
    my class Calls does Callable { method CALL-ME($x) { "object $x" } }
    @got.push: in-map(Calls.new);
}

# Not above: `plan` would be the first call of a routine of Test.
plan 12;

is @got[0], 'map 1 map 2 ', 'in .map';
is @got[1], 'gather', 'in gather';
is @got[2], 'eval', 'in EVAL';
is @got[3], 'class', 'in a method of a class';
is @got[4], 'attribute', 'in the default of an attribute';
is @got[5], 'value', 'as a value';
is @got[6], 'closure', 'in a closure of a callback';
is @got[7], 'own 1', 'a my &name';
is @got[8], 'mixed 1', 'a block with a role mixed in';
is @got[9], 'object 1', 'an object with a CALL-ME';
ok 1, 'the imported routine is called outside';
nok 0, 'and so is another';
