use Test;
use lib 't/lib';

# A `multi` that adds a candidate to a proto its module imported is no export
# of that module; a program that imports the proto itself calls it (#25909).

plan 14;

{
    use FamilyExtender;
    is via(2), 'provider 2', 'the module calls the candidate of the provider';
    is via("s"), 'extender s', '... and its own';
    throws-like q[use FamilyExtender; fam("s")], X::Undeclared::Symbols,
        'the extended family is no export of the extending module';
}

is EVAL(q[use lib 't/lib'; use FamilyExtender; multi fam(Int $n) { "main" }; via(2) ~ "|" ~ via("s") ~ "|" ~ fam(1)]),
    'provider 2|extender s|main', 'a multi of the program is a family of its own';

{
    use FamilyProvider;
    use FamilyExtender;
    is fam(3), 'provider 3', 'imported from the provider, the family has its candidates';
    is fam("s"), 'extender s', '... and those that were added';
    is via("s"), 'extender s', '... which the module calls too';
}

{
    use FamilyExtender;
    use FamilyProvider;
    is fam(3), 'provider 3', 'the same with the extending module first';
    is fam("s"), 'extender s', '... for the added candidate';
}

{
    use FamilyProvider;
    use FamilyExtenderUser;
    is fam("s"), 'extender s', 'the same when another module loads the extending one';
    is user-via("s"), 'extender s', '... and calls it';
}

is-deeply EVAL(q[use lib 't/lib'; use FamilyProvider; use FamilyExtender;
    multi fam(Str $s where "x") { "main $s" }; (fam("x"), fam("y"), via("x"), via("y"))]),
    ("main x", "extender y", "extender x", "extender y"), 'a multi of the program is a candidate for the program alone';

is EVAL(q[use lib 't/lib'; use FamilyExtender; my @r;
    { multi fam(Int $n) { "block" }; @r.push: via(2), fam(1) }; @r.push: via(2); @r.join("|")]),
    'provider 2|block|provider 2', 'a multi in a block is a family of its own';
is EVAL(q[use lib 't/lib'; use FamilyExtender;
    sub f { multi fam(Int $n) { "routine" }; via(2) ~ "|" ~ fam(1) }; f]),
    'provider 2|routine', 'a multi in a routine is a family of its own';
