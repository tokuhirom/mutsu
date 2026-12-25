use Test;

# What a regex says about its own source (#24201).

plan 43;

my sub refused($code, $text, $what = $code) {
    my $message = '';
    { EVAL $code; CATCH { default { $message = .message } } }
    ok $message.subst(/\s+/, ' ', :g).contains($text), $what
        or diag $message;
}

refused 'say "a,b" ~~ /a,b/', 'Unrecognized regex metacharacter , (must be quoted';
refused 'say "a=b" ~~ /a=b/', 'Unrecognized regex metacharacter = (must be quoted';
refused 'say "ab" ~~ /{ 1 + }/', 'Missing';
refused 'say "ab" ~~ /<?{ 1 + }>/', 'Missing';
refused '$_ = "ab"; s/{ 1 + }/x/', 'Missing';
refused 'my regex r { { 1 + } }', 'Missing';
refused 'say "ab" ~~ //', 'Null regex not allowed. Please use .comb if you wanted';
refused 'say "ab" ~~ /<[b..a]>/', 'Illegal reversed character range';
refused 'say "ab" ~~ /<[a-b]>/', 'Unsupported use of - as character range';
refused '$_ = "q"; tr/a-b/x/', 'Unsupported use of - as character range';
refused '$_ = "q"; tr/x/a-b/', 'Unsupported use of - as character range';
refused '$_ = "q"; TR/a-b/x/', 'Unsupported use of - as character range';
refused 'say "aa" ~~ /a{2}/', 'Unsupported use of {N,M} as general quantifier';
refused 'say "aa" ~~ /a{2,}/', 'Unsupported use of {N,M} as general quantifier';
refused 'say "aa" ~~ /a {2,3}/', 'Unsupported use of {N,M} as general quantifier';
refused 'say 1; say "ab" ~~ /<?&foo>/', 'Undeclared routine: foo';
refused 'say 1; say "ab" ~~ /<x=&foo>/', 'Undeclared routine: foo';
refused 'my $s = "ab"; $s ~~ s/<&foo>/x/', 'Undeclared routine: foo';

# A `-` that is itself, and braces that hold code.
is ($_ = 'a-', tr/a-/xy/, $_)[2], 'xy', 'tr with - at the end';
is ($_ = 'a-', tr/-a/xy/, $_)[2], 'yx', 'tr with - at the start';
is ($_ = 'a-', tr/a\-/xy/, $_)[2], 'xy', 'tr with \-';
is ($_ = 'b-', tr/a..b-/xyz/, $_)[2], 'yz', 'tr with - after a range';
is 'aaa' ~~ /a+{2}/, 'aaa', 'a block after a quantifier';
is 'aaa' ~~ /a{ 2 }/, 'a', 'a block with spaces';
is 'aaa' ~~ /{2}a/, 'a', 'a block at the start';

# The zero-width forms of a routine, a scalar and a computed name.
my regex b { b }
my regex c($x) { $x }
my $b = /b/;
my $name = 'alpha';
is 'ab' ~~ /a <?&b>/, 'a', '<?&b>';
nok 'ab' ~~ /a <!&b>/, '<!&b>';
is 'ab' ~~ /a <?&c('b')> ./, 'ab', '<?&c(...)>';
is 'ab' ~~ /a <?$b> ./, 'ab', '<?$b>';
nok 'ab' ~~ /a <!$b>/, '<!$b>';
is 'ab' ~~ /a <?::('alpha')> ./, 'ab', '<?::("alpha")>';
is 'a1' ~~ /a <!::($name)> ./, 'a1', '<!::($name)>';

sub worries($code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close);
    $proc.err.slurp(:close).subst(/\s+/, ' ', :g).comb('Space is not significant here').elems
}
my $prefix = '$_ = "abc"; ';
is worries($prefix ~ 'so /a b/'), 1, 'a space between two literals';
is worries($prefix ~ 'so m/ a b c /'), 2, 'one worry for each space';
is worries($prefix ~ 'so /a [b c]/'), 1, 'inside a group';
is worries($prefix ~ 'my regex r { a b }'), 1, 'in a declared regex';
is worries($prefix ~ 's/a b/x/'), 1, 'in a substitution';
is worries($prefix ~ 'so m:s/a b/'), 0, 'not under :s';
is worries($prefix ~ 'my rule r { a b }'), 0, 'not in a rule';
is worries($prefix ~ 'so /a "b"/; so /a  b/; so /a b+/'), 0, 'not beside a quote, two spaces or a quantifier';
is worries($prefix ~ 'so /a ~ c b x/'), 0, 'not in a ~ b c';

# An `=` or a `,` that is no metacharacter.
my $held = 'bc';
my @parts = <x y>;
is 'abcd' ~~ /a $held = [bc] d/, 'abcd', 'the = of a spaced alias';
is '1x,y' ~~ /1 "@parts.join(",")"/, '1x,y', 'quotes inside an interpolated call';
