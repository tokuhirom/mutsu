use Test;

# A `multi` declared on `constant &name = &other` joins the routine the two
# names share (#24012).

plan 12;

multi sub bar(Int $a) { "int" }
constant &baz = &bar;
multi sub baz(Str $a) { "str" }
is baz("a"), "str", 'the new candidate, by the synonym';
is bar("a"), "str", '... and by the original name';
is baz(1), "int", 'the old candidate, by the synonym';
is &baz("a"), "str", '... through the code value';
is <a b>.map(&baz).join(","), "str,str", '... as a callback';
is &baz.candidates.elems, 2, 'one family of two candidates';
ok &bar === &baz, 'the two names are one routine';
is &baz.name, "bar", 'its name is the original one';

multi sub one(Int $a) { 1 }
constant &two := &one;
multi sub two(Str $a) { 2 }
is two("a"), 2, 'a bound constant';
is one("a"), 2, '... shares the candidate too';

proto sub p(|) {*}
multi sub p(Int $a) { 1 }
constant &q = &p;
multi sub q(Str $a) { 2 }
is q("a") ~ p("a"), "22", 'a family with a proto';

throws-like 'sub solo(Int $a) { 1 }; constant &duo = &solo; multi sub duo(Str $a) { 2 }; 1',
    X::Redeclaration, 'a multi cannot join an only sub';
