use Test;

# A `my token` / `my rule` / `my regex` in a grammar body is
# the body's lexical `&name`, not a method of the grammar (#21416).

plan 10;

grammar G1 {
    token t { a }
    my token t2 { <.t> }
    token TOP { <t2> }
}

nok G1.^methods(:local).map(*.name).grep('t2'),
    'a my token is not listed by .^methods(:local)';
nok G1.^can('t2'), 'a my token is not a method of the grammar';
dies-ok { "a" ~~ /<G1::t2>/ }, '<G1::t2> does not find a my token';
my $m = G1.parse('a');
ok $m, 'an unqualified <t2> in the body calls the my token';
is ~$m<t2>, 'a', 'the my token captures under its name';

grammar G1Sub is G1 { }
ok G1Sub.parse('a'), "an inherited rule still reaches its body's my token";

# The US-ASCII shape: a my token of the same name as a composed/inherited
# rule does not shadow it.
role RC { token BIT { <[01]> } }
grammar GA does RC { }
grammar GC is GA {
    my token BIT { <.GC::BIT> }
    token TOP { <BIT>+ }
}

is ~("1" ~~ /<GC::BIT>/), '1', '<GC::BIT> calls the composed rule, not the my token';
is ~GC.parse('101'), '101', 'an unqualified <BIT> calls the my token, which forwards';

grammar GR {
    my regex w { \w+ }
    my rule pair { <w> '=' <w> }
    token TOP { <pair> }
}
ok GR.parse('a = b'), 'my rule and my regex are body lexicals too';
nok GR.^can('pair') || GR.^can('w'), 'neither is a method';

