use Test;

# A key of an enum that is spelled like a scalar is that variable (#25190).

plan 14;

{
    enum E1 <$a b>;
    is $a, '$a', 'the variable is the enum value';
    is $a.^name, 'E1', 'of the enum\'s type';
    is $a.value, 0, 'with its value';
    is "<$a>", '<$a>', 'in a string';
    is E1::{'$a'}, $a, 'and the stash has it';
    is E1.enums.elems, 2, 'the enum has its keys';
    sub f { $a }
    is f(), '$a', 'a routine sees it';
    dies-ok { EVAL '$a = 3' }, 'it is read-only';
}
{
    enum E2 ('$p' => 5, q => 6);
    is $p.value, 5, 'a key with a value written for it';
    { is $p, '$p', 'an inner block sees it' }
}
{
    my enum E3 <$low-er b>;
    is $low-er, '$low-er', 'a my enum, a name with a hyphen';
}
class C { enum E4 <$k b>; method k { $k } }
is C.k, '$k', 'a method sees the one of its class';
throws-like 'enum E5 <$z b>; my $z = 1; $z', X::Redeclaration, 'a variable of the name is a redeclaration';
is-deeply (EVAL 'enum E6 <$y b>').Hash, %('$y' => 0, b => 1), 'the declaration is still the map';
