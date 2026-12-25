use Test;

# A rule that does not exist dies wherever the regex is matched (#24201).

plan 34;

my &dies = -> &code, $what {
    throws-like &code, X::Method::NotFound, $what, method => 'b', typename => 'Match';
};

$_ = 'ab';
dies { so /<b>/ },                        'so';
dies { ?/<b>/ },                          'prefix ?';
dies { !/<b>/ },                          'prefix !';
dies { if /<b>/ { 1 } else { 2 } },       'if';
dies { /<b>/ && 1 },                      '&&';
dies { /<b>/ ?? 1 !! 2 },                 '?? !!';
dies { my $r = /<b>/; $r.Bool },          '.Bool';
dies { 'ab'.contains(/<b>/) },            '.contains';
dies { 'ab'.subst(/<b>/, '') },           '.subst';
dies { 'ab'.subst(/<b>/, { 1 }, :g) },    '.subst with a block';
dies { my $s = 'ab'; $s.subst-mutate(/<b>/, '') }, '.subst-mutate';
dies { 'ab'.comb(/<b>/).eager },          '.comb';
dies { 'ab'.split(/<b>/).eager },         '.split';
dies { split(/<b>/, 'ab').eager },        'split';
dies { 'ab'.split([/<b>/, 'x']).eager },  '.split with a list';
dies { <ab cd>.grep(/<b>/).eager },       '.grep';
dies { <ab cd>.grep({ /<b>/ }).eager },   '.grep with a block';
dies { <ab cd>.grep(any(/<b>/, 1)).eager }, '.grep with a junction';
dies { <ab cd>.first(/<b>/) },            '.first';
dies { s/<b>// },                         's///';
dies { S/<b>// },                         'S///';
dies { 'ab'.trans(/<b>/ => 'x') },        '.trans';
dies { 'ab'.match(/<b>/, :g) },           '.match(:g)';
dies { (1, 2 ... /<b>/).eager },          'the end of a sequence';
dies { given 'ab' { when /<b>/ { 1 }; default { 2 } } }, 'when';
dies { my sub f($x where /<b>/) { 1 }; f('ab') }, 'where of a parameter';
is $_, 'ab', 'the topic is as it was';
ok 'ab'.contains(/a/), 'an error that was caught does not come back';

# An alternative that is not reached does not die.
is ('ab' ~~ /a || <b>/), 'a', 'the first branch of || matches';

throws-like { 'ab' ~~ /<alpah>/ }, X::Method::NotFound,
    message => /'Did you mean' \s+ "'alpha'"/, 'a close name is suggested';

grammar G {
    token TOP { <nubmer> }
    token number { b }
}
throws-like { G.parse('b') }, X::Method::NotFound, typename => 'G',
    message => /"'number'"/, 'a grammar is asked for its own rules';

# A regex declared outside is there for an EVAL.
my regex foo { b }
is EVAL('"ab" ~~ /<&foo>/'), 'b', 'EVAL sees a lexical regex as <&foo>';
is EVAL('"ab" ~~ &foo'), 'b', 'EVAL sees a lexical regex as &foo';
throws-like '"ab" ~~ /<&nosuch>/', X::Undeclared::Symbols, 'an undeclared <&nosuch>';
