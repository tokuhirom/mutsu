use Test;

# An assignment inside an expression needs a declared target, as a statement does.
my @undeclared =
    'say $w = 2',
    'my $z = $w = 2',
    '($w = 2)',
    'if $w = 2 { }',
    'sub foo($x) { }; foo($w = 1)',
    'my $l = [$w = 3]',
    'my $l = (@w = 2)',
    'my $l = (%w = a => 1)',
    'my $l = ($w := 3)',
    'sub f { return $w = 3 }',
    'my $f = { $w = 3 }',
    'my @a = map { $w = $_ }, 1..3',
    'my $l = ($x = 3); my $x',
    'my $l = ($w += 2)',
    'my $l = ($w //= 2)';

my @declared =
    'my $w; my $l = ($w = 2); $l'                       => 2,
    'our $w; my $l = ($w = 2); $l'                      => 2,
    'my $l = (my $w = 2); my $m = ($w = 3); $m'         => 3,
    'my $a; my $b; $a = $b = 4; $a + $b'                => 8,
    'my $w = 1; { my $l = $w = 5 }; $w'                 => 5,
    'my $*w; my $l = ($*w = 6); $*w'                    => 6,
    'sub f($p is copy) { my $l = $p = 7; $p }; f(1)'    => 7,
    'my $l = ($_ = 8); $_'                              => 8;

plan @undeclared + @declared;

for @undeclared -> $code {
    throws-like { EVAL $code }, X::Undeclared, "refused: $code";
}
for @declared -> (:key($code), :value($expected)) {
    is EVAL($code), $expected, "accepted: $code";
}
