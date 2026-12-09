use Test;

# `<name:ident>` with no space names one rule, `name:ident` (Raku's
# `deflongname` takes the bare colonpair into the name): `<statement:if>`
# calls the proto candidate `statement:if` directly. Only `<name: args>`, with
# the colon set off from what follows, passes arguments. Alma's
# `<else=.statement:if>` (REA sweep #20342).

plan 9;

grammar G {
    token TOP { <statement> }
    proto token statement {*}
    token statement:if {
        if ' ' \d [ ' else ' [ | <else=.blk> | <else=.statement:if> ] ]?
    }
    token statement:blk { <blk> }
    token blk { '{}' }
}

is G.parse('if 1 else {}')<statement><else>.Str, '{}', 'the first alternative';
my $m = G.parse('if 1 else if 2');
ok $m, 'a proto candidate called by its full name parses';
is $m<statement><else>.Str, 'if 2', 'under its alias';

grammar H {
    token TOP { <s:a> }
    proto token s {*}
    token s:a { a }
    token s:b { b }
}
is H.parse('a')<s:a>.Str, 'a', '<s:a> captures under the full name';
nok H.parse('b'), 'and calls only that candidate, not the proto';

grammar K {
    token TOP { <x=.s:a> }
    proto token s {*}
    token s:a { a }
}
is K.parse('a')<x>.Str, 'a', 'an aliased call by full name';

grammar A {
    token TOP { <t: 'b'> }
    token t($c) { $c }
}
ok A.parse('b'), '<name: args> still passes arguments';

is-deeply Q|/<s:a>/|.AST.raku.contains('RakuAST::ColonPair::True.new("a")'), True,
    'the RakuAST name carries the colonpair';
is Q|/<x=.s:a>/|.AST.raku.contains('RakuAST::Regex::Assertion::Alias'), True,
    'an aliased call by full name has an Alias assertion';
