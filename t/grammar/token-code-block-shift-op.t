use Test;

# A `{ ... }` code block inside a `{ ... }`-delimited token body is Raku code:
# the `<` of `+<` must not open a regex angle construct (WebSocket's frame
# grammar, found by the REA-only ecosystem sweep).

plan 3;

my $len;
grammar Frame {
    token TOP { (.) <.len> }
    token len {
        (. ** 2)
        <?{ True }>
        {
            my @c = $/[0].Str.ords;
            $len = (@c[0] +< 8) +| @c[1];
        }
    }
}
ok Frame.parse("xab"), 'the grammar compiles and parses';
is $len, (97 +< 8) +| 98, 'the code block ran with +< and +|';

my $seen;
my token shifty { . { $seen = 1 +< 3 } }
ok "a" ~~ /<shifty>/ && $seen == 8, 'a lexical token with +< in its code block';
