use Test;

plan 5;

my $string = quietly ~/b/;
isa-ok $string, Str, 'stringification accepts a slash-delimited regex operand';
is (quietly ~ /b/), '', 'whitespace before the regex is allowed';
isa-ok (!!/b/), Bool, 'stacked prefix operators accept a regex operand';

my $previous = 'abc' ~~ /a/;
is ~/b./.($previous), 'bc', 'the postfix call binds before stringification';
is 12 / 3, 4, 'slash still divides in infix position';
