use Test;

# A bracketed source that fails is not tried a second time without its brackets.

plan 6;

my $n = 0;
try EVAL '[$n++, die 3]';
is $n, 1, 'a list whose element dies';

$n = 0;
try EVAL '($n++; die 3)';
is $n, 1, 'statements in parentheses that die';

is-deeply EVAL('[my $x = 5; $x + 1]'), [5, 6], 'statements in brackets make an array';
is-deeply EVAL('(6;)'), 6, 'a statement and a semicolon in parentheses';
is EVAL('~< foo bar >'), 'foo bar', 'a prefix before a word list';

try EVAL '[1,, 2]';
is $!.pre, '[1,,', 'the place of an error is in the source as written';
