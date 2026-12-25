use Test;

# #23912: forms that parsed before #23648 was fixed and then did not.

plan 21;

{
    my ($a, $b);
    :($a, $b) := (1, 2);
    is "$a $b", '1 2', 'a signature literal binds declared variables';
    my $c;
    :(:$c is raw) := \(:c(1));
    is $c, 1, '... and a named parameter with a trait';
}

{
    sub infix:<::>($a, $b) is assoc<list> { "<$a $b>" }
    is (1 :: 2), '<1 2>', 'an operator named with colons may take is assoc';
    is &infix:<::>.name, 'infix:<::>', '... and keeps its name';
}
{
    sub infix:<::>($a, $b) is tighter(&infix:<+>) { $a ~ $b }
    is 1 + 2 :: 3, 24, '... and is tighter';
}
{
    sub postfix:<:x>($a) is looser(&infix:<+>) { "p$a" }
    is 1:x, 'p1', 'a postfix that starts with a colon may take is looser';
}
throws-like 'sub f($a) is tighter(&infix:<+>) { }', X::Comp::Trait::Invalid,
    'a routine that is no operator is still refused'
    if $*RAKU.compiler.name eq 'mutsu';
skip 'refused since Rakudo 2026.12' if $*RAKU.compiler.name ne 'mutsu';

{
    my ($x is rw = 1) = 2;
    $x = 5;
    is $x, 5, 'is rw on a declared variable with a default';
    my ($y? is rw, $z) = 1, 3;
    $y++;
    is "$y $z", '2 3', 'is rw on optional variables of a declaration';
}
throws-like 'my (:$x is rw) = 1', X::Trait::Invalid, 'a named one is still refused';
throws-like 'sub f($x is rw = 1) { }', X::Trait::Invalid, 'so is an optional parameter';

is-deeply q:v//, IntStr.new(0, ''), 'q:v//';
is-deeply Q:v{12}, IntStr.new(12, '12'), 'Q:v{12}';

is EVAL('{ $_ }\.($_) given 3'), 3, 'unspace glues a method call to a block statement';
is EVAL("\{ 5 }\\\n    .()"), 5, '... across a line break too';
is EVAL('{ 5 }\ .arity'), 0, '... and with a space';
throws-like 'if 1 { 2 }\.b', X::Syntax::Confused, 'not to the block of an if';

{
    my class Z {
        has $.x is default(constant X = 1);
        method f { X }
    }
    is Z.new.x, 1, 'a constant declared in is default';
    is Z.new.f, 1, '... is one declaration, seen by the methods';
}
throws-like 'class Z { has $.x is default(constant X = 1); constant X = 2 }', X::Redeclaration,
    'a second one is a redeclaration';

throws-like "q:to[E];\x[FF63]\nE\n", X::Comp, 'a stray character after a heredoc marker';
