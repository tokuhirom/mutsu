use Test;

# A regex literal matches the topic when it is asked for its truth; a regex
# declared with `token`, `regex` or `rule` has no topic and is always False.

plan 17;

$_ = 'a';

ok ?rx/a/, 'a literal matches the topic';
nok ?(token { a }), 'an anonymous token';
nok ?(regex { a }), 'an anonymous regex';
nok ?(rule { a }), 'an anonymous rule';

my $token = token { a };
nok $token.Bool, '.Bool of a token in a variable';
nok $token.so, '... .so';
ok $token.not, '... .not';
is ($token ?? 'yes' !! 'no'), 'no', '... in a ternary';
is ($token || 5), 5, '... before ||';
is $token.raku, 'token { a }', '... it is still the token';

my token named { a }
nok &named.Bool, 'a named token';
grammar G { token t { a } }
nok G.^lookup('t').Bool, 'a token of a grammar';

my $ran = 'no';
if token { a } { $ran = 'yes' }
is $ran, 'no', 'the condition of an if';

# As a statement it does not match either.
$/ = Nil;
token { a };
is $/.raku, 'Nil', 'a token as a statement leaves $/ alone';

ok 'a' ~~ $token, 'a smartmatch against it matches';
is <a b>.grep($token), 'a', 'and so does grep';
ok 'xay'.contains($token), 'and .contains';
