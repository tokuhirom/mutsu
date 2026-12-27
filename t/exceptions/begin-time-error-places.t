use Test;

# Where and how the compiler reports an exception that leaves a `BEGIN` or the
# initializer of a `constant`, and two syntax errors of operators (#25039).

plan 35;

sub error-of(Str $code) {
    my $error;
    try { EVAL $code; CATCH { default { $error = $_ } } }
    $error
}

# The text ahead of the place the error points at.
sub ahead-of(Str $code) { error-of($code).?pre // 'no place' }

is ahead-of('constant x = die "a"'), '<BOL>', 'the initializer of a constant dies';
is ahead-of('my constant $x = die "a"'), 'my ', 'behind the scope of the constant';
is ahead-of('my $a; BEGIN { die "a" }'), 'my $a; ', 'a BEGIN that dies';
is ahead-of('my $x = BEGIN die "a"'), 'my $x = ', 'a BEGIN inside an expression';
is ahead-of('constant x = BEGIN die "a"'), 'constant x = ', 'a BEGIN in the initializer of a constant';
is ahead-of('my $a; CHECK { die "a" }'), 'my $a; ', 'a CHECK that dies';
is ahead-of('sub f { die "x" }; constant x = 1 + f'), 'sub f { die "x" }; ', 'behind a string on the same line';

for 'constant x = &foo', 'constant x = 1 + &foo', 'my constant @x = [&foo]', 'constant x = 0 ?? &foo !! 3' -> $code {
    my $error = error-of($code);
    isa-ok $error, X::Comp::BeginTime, "$code leaves a BEGIN";
    like $error.message, /'X::Comp::AdHoc' .* 'compile-time-value for lexical &foo'/, "$code names the routine";
}
is ahead-of('sub g { constant x = &foo; }'), 'sub g { ', 'the place of a constant that reads a missing routine';

# The line of code that starts behind the first one.
is error-of("\nmy \$x = BEGIN die 'a'").line, 2, 'the line of a BEGIN in an expression';
is error-of("\nBEGIN die 'a'").line, 2, 'the line of a BEGIN';
is error-of("\n\nconstant x = die 'a'").line, 3, 'the line of a constant';
is error-of("\nCHECK die 'a'").line, 2, 'the line of a CHECK';
is error-of("\nif 1 \{\n  constant x = die 'a' \}").line, 3, 'the line of a constant in a block';

# Nothing of a BEGIN runs that reads a routine there is none of yet.
my @*ran;
for 'BEGIN { @*ran.push(1); &foo }',
    'BEGIN { @*ran.push(1); if 0 { &foo } }',
    'BEGIN { @*ran.push(1); my $x = { &later } }; sub later { }' -> $code {
    @*ran = ();
    like error-of($code).message, /'compile-time-value'/, "$code is refused";
    is +@*ran, 0, "$code does not run";
}
lives-ok { EVAL 'constant x = { &later }; sub later { 7 }; x.()()' }, 'a block of a constant reads it later';
is EVAL('BEGIN { sub inner { 4 }; my $x = { &inner }; $x()() }'), 4, 'a routine of the BEGIN itself';

my $error = error-of('my $x = 1; ++$x++');
is $error.message, "Operators '++' and '++' are non-associative and require parentheses", '++$x++';
is error-of('my @x = 1; --@x[0]++').message,
    "Operators '--' and '[0]' are non-associative and require parentheses", 'the first postfix is named';
is error-of('my $x = 1; ++$x.succ.pred++').message,
    "Operators '++' and '.succ' are non-associative and require parentheses", 'a method call';
is error-of('my $x = 1; ++$x²').message,
    "Operators '++' and '²' are non-associative and require parentheses", 'a superscript';

is ahead-of('5 + 1. Str'), '5 + 1.', 'a decimal point without a digit';
like error-of('1. + 2').message, /'Decimal point must be followed by digit' .* 'concatenate strings'/,
    'a dot behind which white space stands';
