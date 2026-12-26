use Test;

# A `token`, `rule` or `regex` with a name is a term as well as a statement
# (#24688).

plan 24;

no worries;
my $r = token x { a };
isa-ok $r, Regex, 'a named token as a term is a regex';
is $r.name, 'x', '... with its name';
is $r.raku, 'token x { a }', '... and its text';
ok 'cab' ~~ $r, '... that matches';
is (regex x:sym<a> { a }).name, 'x:sym<a>', 'an extended name';
is (token x-y:foo { a }).name, 'x-y:foo', '... of another adverb';
is (rule pair { a b }).name, 'pair', 'a rule';
ok 'a b' ~~ (rule pair { a b }), '... keeps its spaces';
is (token x($n) { $n }).name, 'x', 'a token with a signature';
is (token x($n) { $n }).arity, 2, '... has it';
is (anon token abc { a }).name, 'abc', 'an anon token knows its name';
is (token { a }).name, '', 'a token without one has none';

is (token q { a }, token r { b }).map(*.name).join(' '), 'q r', 'as elements of a list';
sub made($n) { return token t { $n } }
ok '5' ~~ made(5), 'the regex closes over its scope';
nok '5' ~~ made(6), '... of each call';
nok made(5) === made(5), '... and is a new object each time';

class A { my $r = token x { a }; method r { $r } }
is A.r.name, 'x', 'in a class';
ok A.^can('x'), '... the class takes the method';

grammar G { my $r = token x { a }; token TOP { <x> b } }
is ~G.parse('ab')<x>, 'a', 'a grammar calls the rule of a term';

token unreachable { a }
dies-ok { 'a' ~~ /<unreachable>/ }, 'no rule can call a token outside every class';

my $s = my token x:sym<ab> { <sym> c };
ok 'abc' ~~ $s, 'the "<sym>" of a rule taken as a value';
ok 'abc' ~~ &x:sym<ab>, '... of a rule named by its "&"';
ok 'a+' ~~ (token y:sym<a+> { <sym> }), '... of a term, and it is a literal';
ok 'xy' ~~ (anon token y:sym<y> { <.sym> }), '... of an anon token';
