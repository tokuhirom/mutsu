use v6;
use Test;

# A regex code block takes no signature, but a block nested in it does: a
# placeholder there is the inner block's parameter (#21789, from
# Regex::FuzzyToken's `<?{ @words.map({ $^word, ... }) }>`).

plan 6;

is ~("abc" ~~ /\w+ <?{ (1, 2).map({ $^x }) }>/), 'abc',
    'a closure in an assertion takes its placeholder';

my @seen;
"ab" ~~ /\w+ { @seen = (1, 2, 3).map({ $^n * 2 }) }/;
is-deeply @seen, [2, 4, 6], 'a closure in a plain code block takes its placeholder';

my token t { \w+ <?{ <a b>.grep({ $^w eq 'b' }).elems == 1 }> }
ok "xyz" ~~ /<t>/, 'in a my token too';

ok "q" ~~ /q <?{ (1, 2).map({ $^a + $^b }).head == 3 }>/,
    'two placeholders in the inner block';

throws-like 'say "a" ~~ /a <?{ $^x }>/', X::Placeholder::Block,
    'a placeholder directly in the assertion is still an error';

throws-like 'my %h; say "a" ~~ /a <?{ %h{$^k} }>/', X::Placeholder::Block,
    'a subscript is not a block of its own';
