use Test;

# A class, role or sub declared in a routine reads the variables of the scopes
# around it, also when the block that calls the routine, or calls the
# declaration, has variables of the same names (#24623).

plan 22;

my $b = 7;
my @list = 7, 8;
my &code = { 7 };

{
    sub f { my class K { method z { $b } }; K }
    sub used { my class K { method z { $b } }; my $read = $b; K }
    sub called { my class K { method z { $b } }; K.z }
    sub default { my class K { method z($x = $b) { $x } }; K }
    sub array-in { my class K { method z { @list.elems } }; K }
    sub routine { my class K { method z { code() } }; K }
    sub role-in { my role R { method z { $b } }; R }
    sub closure-in { my class K { method z { { $b }() } }; K }
    sub build { my class K { has $.x; submethod BUILD { $!x = $b } }; K }
    sub attribute { my class K { has $.x = $b }; K }
    sub nested { my sub inner { $b }; &inner }
    sub deep { my $c = { my class K { method z { $b } }; K }; $c() }
    {
        my $b = 8;
        my @list = 1;
        my &code = { 8 };
        is f().z, 7, 'a method of a class of the called sub';
        is used().z, 7, 'the same when the sub reads the variable too';
        is called(), 7, 'a method called in the sub';
        is default().z, 7, "a parameter's default";
        is array-in().z, 2, 'an array';
        is routine().z, 7, 'a code variable';
        is role-in().new.z, 7, 'a role';
        is closure-in().z, 7, 'a closure of the method';
        is build().new.x, 7, 'BUILD';
        is attribute().new.x, 7, "an attribute's default";
        is nested()(), 7, 'a sub';
        is deep().z, 7, 'a class of a closure of the sub';
    }
}

{
    my $closure = { my class K { method z { $b } }; K };
    my $anon = sub { my class K { method z { $b } }; K };
    my class O { method f { my class K { method z { $b } }; K } }
    my $made = $closure();
    {
        my $b = 8;
        is $closure().z, 7, 'a class of a closure';
        is $anon().z, 7, 'a class of an anonymous sub';
        is O.f.z, 7, 'a class of a method';
        is $made.z, 7, 'a class made before the block';
    }
}

{
    my $n = 1;
    sub counter { my class K { method next { $n++; $n } }; K }
    {
        my $n = 10;
        is counter().next, 2, 'a method writes the variable of its scope';
        is $n, 10, "the calling block's variable is untouched";
    }
    is $n, 2, 'the scope sees the write';
    $n = 5;
    { my $n = 20; is counter().next, 6, 'and the method a later store' }
}

{
    sub own { my $b = 3; my class K { my $c = 4; method z { $b + $c } }; K }
    my $b = 8;
    my $c = 9;
    is own().z, 7, "the routine's and the class's own variables stay the nearer ones";
}

{
    sub param($b) { my class K { method z { $b } }; K }
    my $b = 8;
    is param(5).z, 5, 'a parameter of the routine';
}
