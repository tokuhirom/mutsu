use Test;

# Mistakes in a regex are reported while it is compiled, in a literal and in
# the body of a `token` / `rule` / `regex` declaration alike (#23497).

my @cases =
    # A quantifier needs something to repeat, and a count.
    '/a ** 9..8/'     => ['X::Syntax::Regex::QuantifierValue', 'empty Range'],
    '/a ** 3..^3/'    => ['X::Syntax::Regex::QuantifierValue', 'empty Range'],
    '/a ** ^0/'       => ['X::Syntax::Regex::QuantifierValue', 'empty Range'],
    '/a ** b/'        => ['X::Syntax::Regex::SolitaryQuantifier', 'quantifies nothing'],
    '/a **/'          => ['X::Syntax::Regex::SolitaryQuantifier', 'quantifies nothing'],
    '/a* */'          => ['X::Syntax::Regex::SolitaryQuantifier', 'quantifies nothing'],
    '/a * * 3/'       => ['X::Syntax::Regex::SolitaryQuantifier', 'quantifies nothing'],
    '/a$*/'           => ['X::Syntax::Regex::NonQuantifiable', 'produces a match'],
    '/a $?/'          => ['X::Syntax::Regex::NonQuantifiable', 'produces a match'],
    '/<<*/'           => ['X::Syntax::Regex::NonQuantifiable', 'produces a match'],
    '/a»?/'           => ['X::Syntax::Regex::NonQuantifiable', 'produces a match'],
    '/a % ","/'       => ['X::Comp::AdHoc', 'Missing quantifier on the left argument of %'],
    '/a %% ","/'      => ['X::Comp::AdHoc', 'Missing quantifier on the left argument of %%'],
    # A `:` needs an atom to control.
    '/ : a/'          => ['X::Syntax::Regex::SolitaryBacktrackControl', 'preceding atom'],
    '/ a: : /'        => ['X::Syntax::Regex::SolitaryBacktrackControl', 'preceding atom'],
    '/ a* : b /'      => ['X::Syntax::Regex::SolitaryBacktrackControl', 'preceding atom'],
    '/ a+?: b /'      => ['X::Syntax::Regex::SolitaryBacktrackControl', 'preceding atom'],
    '/ a ** 2: b /'   => ['X::Syntax::Regex::SolitaryBacktrackControl', 'preceding atom'],
    '/[ : a ]/'       => ['X::Syntax::Regex::SolitaryBacktrackControl', 'preceding atom'],
    '/ a | : /'       => ['X::Syntax::Regex::SolitaryBacktrackControl', 'preceding atom'],
    '/a: :/'          => ['X::Syntax::Regex::UnrecognizedMetachar', 'metacharacter :'],
    '/a |:/'          => ['X::Syntax::Regex::UnrecognizedMetachar', 'metacharacter :'],
    '/\b/'            => ['X::Obsolete', 'Unsupported use of \b. In Raku please use: <|w>'],
    '/\B/'            => ['X::Obsolete', 'Unsupported use of \B. In Raku please use: <!|w>'],
    # Variables.
    '/$no/'           => ['X::Undeclared', q[Variable '$no' is not declared]],
    '/@no/'           => ['X::Undeclared', q[Variable '@no' is not declared]],
    '/a|[b$no]/'      => ['X::Undeclared', q[Variable '$no' is not declared]],
    '/<$no>/'         => ['X::Undeclared', q[Variable '$no' is not declared]],
    '/<@no>/'         => ['X::Undeclared', q[Variable '@no' is not declared]],
    '/{ $no }/'       => ['X::Undeclared', q[Variable '$no' is not declared]],
    '/<?{ $no }>/'    => ['X::Undeclared', q[Variable '$no' is not declared]],
    '/a ** { $no }/'  => ['X::Undeclared', q[Variable '$no' is not declared]],
    # A hash is no atom, and `%` after an atom is a separator.
    '/%*h/'           => ['X::Syntax::Reserved', 'The use of hash variables in regexes is reserved'],
    '/[%*h]/'         => ['X::Syntax::Reserved', 'The use of hash variables in regexes is reserved'],
    '/a|%*h/'         => ['X::Syntax::Reserved', 'The use of hash variables in regexes is reserved'],
    '/%$_/'           => ['X::Syntax::Reserved', 'The use of hash variables in regexes is reserved'],
    '/<%*h>/'         => ['X::Syntax::Reserved', 'The use of a hash as a regex assertion is reserved'],
    '/<?%*h>/'        => ['X::Syntax::Reserved', 'The use of a hash as a regex assertion is reserved'],
    '/<x=%*h>/'       => ['X::Syntax::Reserved', 'The use of a hash as a regex assertion is reserved'],
    '/a%no/'          => ['X::Comp::AdHoc', 'Missing quantifier on the left argument of %'],
    '/a %no/'         => ['X::Comp::AdHoc', 'Missing quantifier on the left argument of %'],
    '/^%no/'          => ['X::Comp::AdHoc', 'Missing quantifier on the left argument of %'],
;

my @declared =
    'token t { a ** 9..8 }'          => ['X::Syntax::Regex::QuantifierValue', 'empty Range'],
    'rule t { a+ + }'                => ['X::Syntax::Regex::SolitaryQuantifier', 'quantifies nothing'],
    'regex t { a : : b }'            => ['X::Syntax::Regex::SolitaryBacktrackControl', 'preceding atom'],
    'token t { $no }'                => ['X::Undeclared', q[Variable '$no' is not declared]],
    'token t { <sym> }'              => ['X::Comp::AdHoc', 'Can only use <sym> token in a proto regex'],
    'token t { <.sym> }'             => ['X::Comp::AdHoc', 'Can only use <sym> token in a proto regex'],
    'token t { <x=.sym> }'           => ['X::Comp::AdHoc', 'Can only use <sym> token in a proto regex'],
    'token t { <?sym> }'             => ['X::Comp::AdHoc', 'Can only use <sym> token in a proto regex'],
    'token t { <sym("a")> }'         => ['X::Comp::AdHoc', 'Can only use <sym> token in a proto regex'],
    'token t { $<x>=<.sym> }'        => ['X::Comp::AdHoc', 'Can only use <sym> token in a proto regex'],
    'token t:foo<a> { <sym> }'       => ['X::Comp::AdHoc', 'Can only use <sym> token in a proto regex'],
;

my @accepted =
    '/a ** 3^..3/', '/a ** 0/', '/a ** 2..*/', '/a **: 2..3/', '/a $ */', '/a $ ** 2/',
    '/<< +a/', '/a$. b/', '/$^/', '/a? % ","/', '/a? %% ","/', '/a+ % "," : b/', '/a*: b/',
    '/a :/', '/[a] : b/', '/^:/', '/^ : a/', '/a$:/', '/<alpha>: b/',
    '/:state $z = 1; a/', '/:temp $_ = 3; a/', '/:our $z = 1; a/', '/:constant $z = 1; a/',
    '/:my $x = 3; $x/', '/:my @x = 3; @x <?{ $x[0]:!exists }>/'.subst('$x', '@x'),
    'my $r = /b/; /$r/', 'my @r = 1; /@r/', '/(a) $0/', '/$<x>=[a] $<x>/', '/$*OUT/',
    'sub f($p) { /$p/ }', '/a { $/ } b/', '/a { $¢ } b/', 'for 1 { /$_/ }',
    'my grammar G { token t($x) { $x } }', 'grammar G { token t { :my $y = 1; $y <u($y)> }; token u($z) { $z } }',
    'my grammar G { proto token t {*}; token t:sym<a> { <sym> b } }',
    'my grammar G { token t:sym<a> { <.sym> } }',
    'my grammar G { token t { a # not <sym>, nor ${x} or a ** 1 .. 2' ~ "\n" ~ '} }',
    'my grammar G { token t { \'<sym>\' "-" \- <[ \- : ]> } }',
;

plan 2 * (@cases + @declared) + @accepted + 9;

sub check($code, $type, $message) {
    my $error = do { try EVAL $code; $! };
    is $error.^name, $type, "$code is refused";
    ok $error.message.words.join(' ').contains($message), 'and says why';
}
check .key.fmt('"a" ~~ %s'), |.value for @cases;
check .key.fmt('grammar :: { %s }'), |.value for @declared;

for @accepted -> $code {
    lives-ok { EVAL "my \$ = do \{ $code \}; 1" }, "$code.lines()[0] is accepted";
}

nok "aaa" ~~ /^ [a? % ','] $/, 'a? % "," takes one item';
is ~("a," ~~ /a? %% ','/), 'a,', 'a? %% "," takes the separator after it';
is ~("ab" ~~ /^: a/), 'a', 'a : after an anchor';
is ~("ab" ~~ /b$:/), 'b', 'a : after an end anchor';
nok "aab" ~~ /^ a+: ab/, 'a+: does not give back';

my $a = 'a';
nok "aaa" ~~ /^ a **: 2..3 a/, 'a **: commits to its repetitions';
nok "aaa" ~~ /^ $a **: 2..3 a/, 'and so does a quantified variable';
nok "aaab" ~~ /^ $a+: ab/, '$a+: does not give back';
is ~("aaa" ~~ /^ a **:! 2..3 a/), 'aaa', 'a **:! gives back';
