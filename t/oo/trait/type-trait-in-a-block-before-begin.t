use Test;

# The user traits of a lexical type run where its declaration is compiled, in
# source order with the `BEGIN`s around it, and once (#23411).

plan 21;

my @log is default(Nil);

multi trait_mod:<is>(Mu:U $type, :$seen!) {
    @log.push: "$type.^name()" ~ ($seen === True ?? '' !! "($seen)");
}
multi trait_mod:<is>(Mu:U $type, :$added!) {
    $type.^add_method('added', method { 'added' });
}
sub note-it($what) { @log.push: $what }

{
    BEGIN @log.push: 'first';
    my class C1 is seen { method m { 'm' } }
    BEGIN @log.push: 'after class';
    my role R1 is seen { method r { 'r' } }
    BEGIN @log.push: 'after role';
    my subset S1 of Int is seen where * > 2;
    BEGIN @log.push: 'after subset';
    my enum E1 is seen <e1 e2>;
    BEGIN @log.push: 'after enum';
    my grammar G1 is seen('arg') { token TOP { a } }
    BEGIN note-it('called');

    is C1.m, 'm', 'the class works';
    is (class { also does R1 }).r, 'r', 'the role works';
    ok 3 ~~ S1 && 2 !~~ S1, 'the subset works';
    is e2.value, 1, 'the enum works';
    is ~G1.parse('a'), 'a', 'the grammar works';
}

sub never-called {
    my class C2 is seen { }
}

my @types;
for ^2 {
    my class C3 is seen { has $.x = 5 }
    my role R3 is seen { }
    BEGIN @log.push: 'end';
    @types.push: C3;
}
ok @types[0] === @types[1], 'one type for a loop';

# A class that reads a variable of the unit.
my $count = 1;
for ^2 {
    my class C4 is seen {
        has $.x = $count;
        method bump { $count++ }
    }
    C4.bump;
    is C4.new.x, $count, 'the default is read when an object is made';
}
is $count, 3, 'a method writes the variable';

# What the trait adds stays.
{
    my class C5 is added { }
    is C5.added, 'added', 'a method for a class';
    my role R5 is added { method own { 'own' } }
    is R5.added, 'added', 'a method for a role';
    my class C6 does R5 { }
    is C6.added, 'added', '... which a class gets';
    is C6.own, 'own', '... beside its own';
}
role Top is added { }
is Top.added, 'added', 'a method for a role of the unit';

# A BEGIN that names the type.
{
    my class C7 is seen { method m { 7 } }
    is (BEGIN C7.m), 7, 'a BEGIN calls a method of the class';
    is C7.m, 7, 'and so does the block';
}

# The name stays in its block.
{
    my class C8 is seen { method m { 'inner' } }
    is C8.m, 'inner', 'the class of the block';
}
{
    my class C8 { method m { 'other' } }
    is C8.m, 'other', 'another class of the name';
}
nok (try ::('C8')) ~~ Mu:D, 'no class of the name outside';
is ~(^3).map({ my class C9 is seen { method m { 9 } }; C9.m }), '9 9 9', 'in a map';

is-deeply @log.List, ('first', 'C1', 'after class', 'R1', 'after role', 'S1',
    'after subset', 'E1', 'after enum', 'G1(arg)', 'called', 'C2', 'C3', 'R3',
    'end', 'C4', 'C7', 'C8', 'C9'), 'each trait ran once, in source order';
