use Test;

# A quoted literal in a rule body is text. A token whose parameter is
# optional, defaulted or typed has its body rewritten with the bound value,
# and that rewrite must not take a quoted `'{'` for a code block, `'<'` for a
# subrule call or `'$type'` for the parameter (#20744).

plan 9;

my @seen;

grammar G { token TOP { <uq('T')> }; token uq($type?) { '{' { @seen.push($type) } } }
ok G.parse('{'), "quoted '\{' before a code block parses";
is-deeply @seen, ['T'], 'the code block still sees the optional parameter';

grammar H { token TOP { <uq('T')> }; token uq($type?) { '{' $type } }
ok H.parse('{T'), "the parameter after a quoted '\{' is interpolated";

grammar K { token TOP { <uq('T')> }; token uq($type?) { '$type' } }
ok K.parse('$type'), "'\$type' inside quotes is literal text";
nok K.parse('T'), 'and does not match the bound value';

grammar L { token TOP { <uq('T')> }; token uq($type?) { '<' <ident> { @seen.push($type) } } }
@seen = ();
ok L.parse('<a'), "quoted '<' is not a subrule call";
is-deeply @seen, ['T'], 'the code block after it sees the parameter';

grammar M { token TOP { <uq('{{{')> }; token uq(Str $open = '') { '{{{' <?{ $open eq '{{{' }> \w+ '}}}' } }
ok M.parse('{{{x}}}'), 'a typed parameter read in an assertion after quoted braces';

grammar N {
    token TOP { <unquote('Q.Ident')> }
    token unquote($type?) { '{{{' <ident> <?{ !$type || ~$<ident> eq 'x' }> '}}}' }
}
ok N.parse('{{{x}}}'), "Alma's unquote shape";
