use lib 't/lib';
use Test;

# A slang production that calls the core `block` rule gets a block, whatever
# the braces hold (`{}` is not an empty hash there), and the text after the
# closing brace is the production's own: an `*` right after it is not an infix
# missing its right operand (#20026, EEL's `[ {} ]*`). Checked against rakudo
# (RakuAST frontend).

use BlockThenTokenSlang;

plan 3;

my $runs = 0;
repeat-it { $runs++ } * 3;
is $runs, 3, 'a block followed by the production\'s own `*`';

repeat-it {} * 2;
pass 'an empty block followed by `*` parses';

repeat-it { a => 1 } * 1;
pass 'braces holding a pair are a block, not a hash composer';
