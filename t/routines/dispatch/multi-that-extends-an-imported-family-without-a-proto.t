use Test;
use lib 't/lib';

# The candidates that a module adds to an imported family are seen beside the
# family's own when its module declares no `proto`, or an `our` one (#25909).

plan 11;

my ($int, $str, $rat) = 5, 's', 1.5;

{
    use FamilyWithoutProto;
    use FamilyWithoutProtoExtender;
    is plain-fam($int), 'extender 5', 'the added candidate';
    is plain-fam($str), 'provider s', '... and the one of the provider';
}

{
    use FamilyWithoutProtoExtender;
    use FamilyWithoutProto;
    is plain-fam($int), 'extender 5', 'the same with the extending module first';
    is plain-fam($str), 'provider s', '... for the one of the provider';
    is plain-via($int), 'extender 5', '... and the extending module calls its own';
}

{
    use FamilyWithoutProto;
    use FamilyWithoutProtoExtender;
    multi plain-fam(Rat $x) { "block $x" }
    is plain-fam($int), 'extender 5', 'beside a candidate of the block';
    is plain-fam($rat), 'block 1.5', '... which is called too';
}

throws-like q[use FamilyWithoutProtoExtender; plain-fam(5)], X::Undeclared::Symbols,
    'the extending module alone exports no family';

{
    use FamilyOfOurProto;
    use FamilyOfOurProtoExtender;
    is our-fam($int), 'extender 5', 'a family of an `our proto`';
    is our-fam($str), 'provider s', '... with the one of the provider';
}

is EVAL(q[use lib 't/lib'; use FamilyWithoutProtoExtender; multi plain-fam(Rat $x) { "main" }; plain-fam(1.5) ~ plain-via(5)]),
    'mainextender 5', 'a multi beside the extending module alone is a family of its own';
