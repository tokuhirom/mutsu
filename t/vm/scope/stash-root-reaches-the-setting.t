use Test;

plan 15;

# `::<NAME>` looks a name up in the scopes around it, the setting included.

is ::<Int>, Int, '::<Int> is the type';
is ::<Int>.^name, 'Int', '... and can be called on';
is ::{'Int'}, Int, '::{...} finds it too';
is-deeply ::<Str Int>, (Str, Int), 'several words are a slice';
is-deeply ::{'Str', 'Int'}, (Str, Int), 'several keys are a slice';
is ::<&uc>('a'), 'A', '::<&uc> is the routine';
is LEXICAL::<Int>, Int, 'LEXICAL:: ends in the setting';
ok ::<Nope> === Nil, 'an unknown name is Nil';
ok MY::<Int> === Nil, 'MY:: does not reach the setting';

sub f { ::<Int> }
is f(), Int, 'inside a routine';

my $x = 3;
is ::<$x>, 3, 'a variable';

class Foo { }
is-deeply ::<Foo Int>, (Foo, Int), 'an own type beside a core one';

{
    my class Rat { method own { 7 } }
    is ::<Rat>.own, 7, 'an own type hides the core one';
}

my $name = 'Pair';
is ::{$name}.new(1, 2), (1 => 2), 'a computed name';

{
    my class Str { method own { 8 } }
    is LEXICAL::<Str>.own, 8, 'LEXICAL:: finds the own type first';
}
