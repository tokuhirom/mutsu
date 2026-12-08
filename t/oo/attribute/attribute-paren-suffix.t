use Test;

# A parenthesized suffix after an attribute's name is accepted and discarded,
# as rakudo does (`has Code %.behaviors(Str)`, Test::Lab, #20552).

plan 6;

class T {
    has Code %.behaviors(Str);
    has %.b(Int);
    has $.s(Int) = 3;
    has @.d(1, ")",);
    has $.x();
}
my $t = T.new;
is $t.behaviors.^name, 'Hash[Code]', 'the value type is kept';
is $t.behaviors.keyof.^name, 'Str(Any)', 'the key type stays the default';
is $t.b.keyof.^name, 'Str(Any)', 'whatever the suffix names';
is $t.s, 3, 'a default after the suffix';
is $t.d.^name, 'Array', 'a suffix list with a quoted paren and a trailing comma';
is-deeply $t.x, Any, 'an empty suffix';
