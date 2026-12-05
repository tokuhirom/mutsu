use Test;

# Lingua::NumericWordForms composes its language tokens onto a grammar type
# with `but` before asking that grammar to parse a worded number.
plan 2;

role Words {
    token word { 'five' }
    token count { <word> \h+ 'hundred' }
}
grammar Numbers {
    token TOP { <count> }
}

my $parser = Numbers but Words;
is $parser.parse('five hundred').Str, 'five hundred',
    'a grammar type mixed with a role resolves its token subrules';
is $parser.parse('six hundred'), Nil, 'a nonmatching word still fails';
