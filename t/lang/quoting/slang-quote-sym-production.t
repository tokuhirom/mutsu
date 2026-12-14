use Test;
use lib 't/lib';
use QuoteSymSlang;

plan 3;

# A slang's `quote:sym<...>` production is tried where a term starts, and the
# node its action makes stands for it (#21794).

is `abc`, 'cba', 'the backtick literal is the action node';
my $x = `xy` ~ '!';
is $x, 'yx!', 'it is a term inside a larger expression';
is 'plain', 'plain', 'ordinary quotes still parse';
