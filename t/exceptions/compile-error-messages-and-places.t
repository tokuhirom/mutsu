use v6;
use Test;

# What a compile error says and where it points (#24817): the worries of the
# unit next to it, a regex that does not end, a keyword without white space.

# The report of the program `source`, without its first line.
sub report(Str $source --> Str) {
    my $run = run $*EXECUTABLE, '-e', $source, :out, :err;
    $run.out.slurp(:close);
    $run.err.slurp(:close).lines.skip(1).join("\n").subst("\x23CF", '<HERE>', :g).trim
}

# The messages of the error of `source`, each with the length of the text ahead
# of the place it points at.
sub messages(Str $source --> Str) {
    try EVAL $source;
    my $error = $!;
    return 'no error' without $error;
    my @parts = $error ~~ X::Comp::Group
        ?? (|$error.sorrows, |($error.panic // Empty)) !! ($error,);
    @parts.map({ .message.lines[0].subst(/ ' (corresponding' .*/, '') ~ ' @' ~ .pre.chars }).join(' | ')
}

constant $metachar = 'Unrecognized regex metacharacter';
constant $quoted   = '(must be quoted to match literally)';
constant $slash    = "Unable to parse regex; couldn't find final '/'";
constant $angle    = "Unable to parse expression in metachar:sym<assert>; couldn't find final '>'";
constant $paren    = "Unable to parse expression in metachar:sym<( )>; couldn't find final ')'";
constant $bracket  = "Unable to parse expression in metachar:sym<[ ]>; couldn't find final ']'";
constant $open     = 'Regex not terminated.';
constant $null     = 'Null regex not allowed. Please use .comb if you wanted to produce a';

for (
    '/abc'       => "$open @4 | $slash @4",
    '/a; b'      => "$metachar ; $quoted @1 | $slash @3",
    '/a, b/'     => "$metachar , $quoted @1 | $slash @3",
    '/a</'       => "$metachar < $quoted @1",
    '/<"a"/'     => "$metachar < $quoted @1 | $metachar \" $quoted @1 | $slash @3",
    '/a <"b"/'   => "$metachar < $quoted @1 | $slash @4",
    '/(<"a")/'   => "$metachar < $quoted @2 | $metachar \" $quoted @2 | $paren @4",
    '/<[a/'      => "$metachar < $quoted @1 | $metachar [ $quoted @1 | $slash @3",
    '/<1a/'      => "$metachar < $quoted @1 | $open @2 | $slash @2",
    '/<[a]/'     => "$angle @5",
    '/<+a-[b/'   => "$angle @4",
    '/<a b'      => "$open @5 | $angle @5",
    '/a<b'       => "$angle @4",
    '/<a(1)/'    => "$angle @6",
    '/<$x a/'    => "$angle @4",
    '/(a'        => "$open @3 | $paren @3",
    '/(a]'       => "$paren @3",
    '/[a|'       => "$open @4 | $open @4 | $bracket @4",
    '/)'         => "$null @1 | $slash @1",
    '/a # b'     => "$open @6 | $slash @6",
    'if 1 { say /abc }' => "$slash @16",
    '/a{ 1'      => 'Missing block @5',
    '/<?{1/'     => 'Missing required term after infix @6',
) {
    is messages(.key), .value, "the parts of { .key }";
}

is messages('5.'), 'Decimal point must be followed by digit @2 | Malformed postfix call @2',
    'both complaints about a lone decimal point have a place';

for <if unless while until for given when with without default> -> $word {
    is messages("($word)"), "Whitespace required after keyword '$word' @" ~ 1 + $word.chars,
        "($word)";
}

is messages('&& 1'), 'Two terms in a row @2', 'a second term after a bare &&';
is messages('say qq[a {5 +} b]'), 'Missing required term after infix @13',
    'an error in a closure of qq[ ] has a place';
is messages('say q:c/a {5 +} b/'), 'Missing required term after infix @14',
    'an error in a closure of q:c/ / has a place';

for '* = 5', '(*) = 5', 'my @a = 1; @a.map(* = 5)' -> $source {
    throws-like $source, X::Assignment::RO, message => 'Cannot modify an immutable Whatever (*)';
}
throws-like '** = 5', X::Assignment::RO, message => 'Cannot modify an immutable HyperWhatever (**)';
throws-like 'my $x = 1 = 5', X::Assignment::RO, message => 'Cannot modify an immutable Int (1)';
throws-like '[1, "a" = 5]', X::Assignment::RO, message => 'Cannot modify an immutable Str (a)';

# Worries next to an error.
given report('1; my Int $x = "a"; foo()') {
    ok .contains("Undeclared routine:\n    foo used at line 1"), 'the error is reported';
    ok .contains('Other potential difficulties:'), 'the worries follow';
    ok .contains('Useless use of constant integer 1 in sink context'), 'with their messages';
}
nok report('1; my $x = ;').contains('Useless use'),
    'an error of the parse comes before the worries are known';

is report('class A { has $!a }; class B is A { method m { $!a } }').lines.tail,
    '------> class A { has $!a }; class B is A { method m { <HERE>$!a } }',
    'an attribute of the parent points into the class that lacks it';

done-testing;
