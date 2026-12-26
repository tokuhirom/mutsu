use v6;
use Test;

# A token, rule or regex of a grammar is a regex code object, however a program
# gets hold of it (#24695).

plan 34;

grammar G {
    token x { a }
    token y:sym<k> { <sym> }
    proto token p {*}
    token p:sym<one> { <sym> }
    token with-arg($n) { a ** { $n } }
}

for 'lookup' => G.^lookup('x'), 'find_method' => G.^find_method('x'), 'can' => G.can('x')[0],
    '^can' => G.^can('x')[0], 'method_table' => G.^method_table<x> {
    my $how = .key;
    my $rule = .value;
    is $rule.^name, 'Regex', "$how answers a Regex";
    is ~('bab' ~~ $rule), 'a', "a string matches what $how answers";
}

my $x = G.^lookup('x');
is 'banana'.subst($x, 'o', :g), 'bonono', '.subst takes the rule';
is 'banana'.comb($x).elems, 3, '.comb takes the rule';
is 'banana'.match($x).from, 1, '.match takes the rule';
is-deeply <a b ab>.grep($x).List, ('a', 'ab'), '.grep takes the rule';
is (do given 'a' { when $x { 'yes' }; default { 'no' } }), 'yes', 'when takes the rule';
my &call = $x;
is ~('ba' ~~ /b <&call>/), 'ba', 'a pattern calls the rule through a code variable';

is $x.name, 'x', 'the rule has its name';
is $x.package.^name, 'G', '... and its package';
ok $x === G.^find_method('x'), 'two lookups answer one object';
is $x.WHICH, G.^lookup('x').WHICH, '... with one identity';
nok $x === G.^lookup('p'), 'another rule is another object';
is $x.candidates.elems, 1, 'a rule is its own candidate';
is $x.cando(\(1)).elems, 1, '... which takes one argument';
is G.^lookup('with-arg').signature.params[1].name, '$n', 'the signature lists the parameters';

my $p = G.^lookup('p');
is $p.is_dispatcher, True, 'a proto token is a dispatcher';
nok $x.is_dispatcher, '... and another rule is not';
is $p.candidates.elems, 0, 'a proto token lists no candidates';
is G.^lookup('y:sym<k>').name, 'y:sym<k>', 'a rule with a :sym has its long name';
ok 'k' ~~ G.^lookup('y:sym<k>'), '... and matches its <sym>';

grammar H is G { token x { b } }
is H.can('x').elems, 2, '.can answers the rule of each class that declares one';
is H.can('x').map(*.package.^name).join(' '), 'H G', '... the nearest first';
is G.can('nope').elems, 0, '... and none for another name';

role R { token r { r } }
grammar C does R { }
is C.^lookup('r').package.^name, 'R', 'a rule that a role gives belongs to the role';
is ~('r' ~~ C.^lookup('r')), 'r', '... and matches';
