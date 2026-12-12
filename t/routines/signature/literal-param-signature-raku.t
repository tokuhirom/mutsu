use Test;

# A literal parameter (`sub f(1)`) binds no variable: its `.name` is empty and
# `Parameter.raku` / `Signature.raku` render the literal itself, not the
# internal placeholder (#21310).

plan 9;

sub f(1, $x) {}
my $p = &f.signature.params[0];
is $p.raku, '1', 'a numeric literal parameter renders as the literal';
is $p.name.raku, '""', 'its .name is empty';
is &f.signature.raku, ':(1, $x)', 'Signature.raku shows the literal';
is &f.signature.params[1].name, '$x', 'the next parameter keeps its name';

sub g("a") {}
is &g.signature.params[0].raku, '"a"', 'a string literal parameter';
is &g.signature.raku, ':("a")', 'its Signature.raku';

sub k(1.5) {}
is &k.signature.raku, ':(1.5)', 'a Rat literal parameter';

multi h(0) { "zero" }
multi h($n) { "n" }
is h(0) ~ h(5), 'zeron', 'a literal parameter still dispatches on its value';
is-deeply $p.constraint_list, (1,), 'its constraint is the literal';
