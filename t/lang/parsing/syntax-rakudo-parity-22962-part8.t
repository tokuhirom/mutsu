use Test;

# #22962, part 8: more constructs that rakudo 2026.11 parses and
# mutsu-syntax rejected. Expectations are rakudo's.

plan 7;

{
    my @a = 1, 2;
    my @b = 1, 1;
    is-deeply @a >>+<<< @b, [2, 4], '>>+<<< is the hyper of +<';
    is-deeply @a >>+<< @b, [2, 3], '>>+<< is still the hyper of +';
}
{
    my $a = DOC BEGIN { 1 };
    is $a, Any, 'a DOC phaser is Nil as a value without --doc';
}
{
    class C { has $.a'b = 2; method m { $!a'b } }
    is C.new.a'b, 2, 'an apostrophe in a public attribute name';
    is C.new.m, 2, 'and through its private name';
}
{
    constant infix:<plus> = &infix:<+>;
    pass 'a constant with an operator name';
}
dies-ok { EVAL 'require Foo:from<Perl5>' }, 'require with :from parses, and fails to load';
