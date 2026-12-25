use Test;

# The candidates a deferral visits stand in the order of their declared types,
# whatever order they were declared in (#24176).

plan 8;

my @log;
sub visits(&code) { @log = (); code(); @log.join(' ') }

{
    my multi f(Any $x)  { @log.push("Any$x") }
    my multi f(Cool $x) { @log.push("Cool$x"); nextsame }
    my multi f(Int $x)  { @log.push("Int$x"); nextwith(6) }
    is visits({ f(5) }), 'Int5 Cool6 Any6', 'nextwith goes to the next wider candidate';
}

{
    my proto g($) {*}
    my multi g(Any $x)  { @log.push("Any$x"); nextsame }
    my multi g(Cool $x) { @log.push("Cool$x"); callwith($x + 1) }
    my multi g(Mu $x)   { @log.push("Mu$x") }
    my multi g(Int $x)  { @log.push("Int$x"); nextwith($x + 1) }
    is visits({ g(5) }), 'Int5 Cool6 Any7 Mu7', 'the same under a proto, with callwith';
}

{
    my multi h(Any $x)     { @log.push('Any') }
    my multi h(Numeric $x) { @log.push('Numeric'); nextsame }
    my multi h(Real $x)    { @log.push('Real'); nextsame }
    my multi h(Int $x)     { @log.push('Int'); nextsame }
    is visits({ h(5) }), 'Int Real Numeric Any', 'a role before the role it does';
}

{
    my multi i(Real $x)              { @log.push('Real') }
    my multi i(Int $x)               { @log.push('Int'); nextsame }
    my multi i(Int $x where * > 0)   { @log.push('pos'); nextsame }
    is visits({ i(5) }), 'pos Int Real', 'the unconditional candidate of the type is visited too';
}

{
    my multi j(Any $x, Any $y) { @log.push('Any-Any') }
    my multi j(Int $x, Any $y) { @log.push('Int-Any'); nextsame }
    my multi j(Int $x, Int $y) { @log.push('Int-Int'); nextsame }
    is visits({ j(1, 2) }), 'Int-Int Int-Any Any-Any', 'two parameters';
}

{
    my class C {
        multi method m(Numeric $x, Any $y) { @log.push('Numeric') }
        multi method m(Real $x, Any $y)    { @log.push('Real'); nextsame }
        multi method m(Int $x, Any $y)     { @log.push('Int'); nextsame }
        multi method m(Int $x, Int $y)     { @log.push('Int-Int'); nextsame }
    }
    is visits({ C.new.m(1, 2) }), 'Int-Int Int Real Numeric', 'multi methods';
}

{
    my class P {
        multi method m(Any $x) { @log.push('PAny') }
        multi method m(Int $x) { @log.push('PInt'); nextsame }
    }
    my class C is P {
        multi method m(Any $x)  { @log.push('Any'); nextsame }
        multi method m(Cool $x) { @log.push('Cool'); nextsame }
        multi method m(Int $x)  { @log.push('Int'); nextsame }
    }
    my $visited = visits({ C.new.m(5) });
    ok $visited.starts-with('Int '), 'the winner of a subclass first';
    ok $visited.index('Cool') < $visited.index(' Any'), 'its Cool before its Any';
}
