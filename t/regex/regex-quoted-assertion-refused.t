use Test;

# No assertion starts with a quote, and rakudo names both characters it could
# not read.

plan 13;

sub refusal($code) {
    try EVAL $code;
    $! ?? $!.gist !! ''
}

for '/<?"b">/', '?', '/<!"b">/', '!', '/<"b">/', '"', "/<?'b'>/", '?' -> $code, $char {
    my $text = refusal($code);
    ok $text.contains('Unrecognized regex metacharacter <'), "$code: the angle is named";
    ok $text.contains("Unrecognized regex metacharacter $char"), "$code: the character after it is named";
    ok $text.contains("Unable to parse regex"), "$code: the regex could not be parsed";
}

ok '"b"' ~~ / <?before '"b"'> /, 'a quote inside a lookahead is fine';
