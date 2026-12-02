use Test;

# `<sym>` in a `:sym<...>` candidate matches the candidate's sym text and
# captures it as `$<sym>`, as raku-doc documents (Language/grammars.rakudoc,
# the `<sym>` section). rakudo 2026.11 under RakuAST sets no `$<sym>` here; that
# is a recorded divergence (docs/rakudo-divergences.md B8, #18697).

plan 6;

# The documentation's own example.
my $made = grammar Foo {
    token TOP { <letter>+ }
    proto token letter {*}
          token letter:sym<R> { <sym> }
          token letter:sym<a> { <sym> }
          token letter:sym<k> { <sym> }
          token letter:sym<u> { <sym> }
          token letter:sym<*> {   .   }
}.parse("I ♥ Raku", actions => class {
    method TOP($/) { make $<letter>.grep(*.<sym>).join }
}).made;
is $made, 'Raku', 'the documented <sym> example keeps only the sym letters';

grammar G {
    token TOP { <a> }
    proto token a {*}
    token a:sym<bar> { <sym> }
}
my $m = G.parse("bar", :rule<a>);
is ~$m<sym>, 'bar', '$<sym> holds the sym text';
is $m.hash.keys.sort.join(','), 'sym', 'sym is the only named capture';
is ~G.parse("bar")<a><sym>, 'bar', '... reached through a parent rule too';

my $seen;
G.parse("bar", :rule<a>, :actions(class {
    method a:sym<bar>($/) { $seen = ~$<sym> }
}));
is $seen, 'bar', 'the action method reads $<sym>';

grammar H {
    proto token t {*}
    token t:sym<+> { <sym> \d }
}
is ~H.parse("+1", :rule<t>)<sym>, '+', 'a punctuation sym is captured too';
