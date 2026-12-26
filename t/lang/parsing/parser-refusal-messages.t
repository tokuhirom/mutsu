use Test;

# Wrong code the parser took for something else, or refused with a list of what
# it expected, is refused with rakudo's own words (#24167).

plan 52;

# The compile error of $code: its class and message on one line.
sub refused(Str $code, Str $class, Str $message) {
    my $error;
    {
        EVAL "if 0 \{ $code\n}";
        CATCH { default { $error = $_ } }
    }
    subtest "refused: $code", {
        plan 2;
        is $error.^name, $class, 'class';
        ok ($error ?? $error.message.words.join(' ') !! '').contains($message), 'message'
            or diag $error.message;
    }
}

sub accepted(Str $code, $value) {
    is-deeply EVAL($code), $value, "accepted: $code";
}

my constant AdHoc = 'X::Comp::AdHoc';

# C's and Perl's operators.
refused '1 ? 2 : 3', 'X::Obsolete', 'Unsupported use of ? and : for the ternary conditional operator';
refused '5 . 6', 'X::Obsolete', 'Unsupported use of . to concatenate strings';
refused 'my $h; $h->[0]', 'X::Obsolete', 'Unsupported use of ->[] as postfix dereferencer';
refused 'my $h; $h->{0}', 'X::Obsolete', 'Unsupported use of ->{} as postfix dereferencer';
refused 'my $h; $h->(0)', 'X::Obsolete', 'Unsupported use of ->() as postfix dereferencer';
refused 'foreach 1, 2 { }', 'X::Obsolete', "Unsupported use of 'foreach'";
refused 'my $x = undef', 'X::Obsolete', 'Unsupported use of undef as a value';
refused 'rand(5)', 'X::Obsolete', 'Unsupported use of rand(N)';
refused '<STDIN>', 'X::Obsolete', 'Unsupported use of <STDIN>';
refused 'do { 1 } while 0', 'X::Obsolete', 'Unsupported use of do...while';

# `?? !!`.
refused '1 ?? 2', 'X::Syntax::Confused', 'Confused: Found ?? but no !!';
refused '1 ?? 2 ; 3', 'X::Syntax::Confused', 'Confused: Found ?? but no !!';
refused '1 ?? 2 : 3', 'X::Syntax::ConditionalOperator::SecondPartInvalid', 'Please use !! rather than :';
refused '1 ?? 2,3 !! 4', 'X::Syntax::ConditionalOperator::PrecedenceTooLoose', 'Precedence of , is too loose';
refused '1 ?? 2 !!', AdHoc, 'Missing required term after infix';

# An operator without its right side.
refused 'my $x; $x += ;', AdHoc, 'Missing required term after infix';
refused 'my $x; $x //= ;', AdHoc, 'Missing required term after infix';
refused 'my @a; @a[0] ~= ;', AdHoc, 'Missing required term after infix';
refused 'my $x; ($x += )', AdHoc, 'Missing required term after infix';
refused '1 .. ;', AdHoc, 'Missing required term after infix';
refused '5 ! 3', AdHoc, 'Negation metaoperator not followed by valid infix';

# A list operator's arguments do not start with a comma.
my constant InTerm = 'X::Syntax::InfixInTermPosition';
refused 'say , 1', InTerm, 'found infix , instead';
refused 'print , 1', InTerm, 'found infix , instead';
refused 'say ,', InTerm, 'found infix , instead';
refused 'sub foo(|) { }; foo , 1', InTerm, 'found infix , instead';

# Brackets.
refused '{ 1 ) }', 'X::Syntax::Missing', 'Missing block';
refused 'sub f { ) }', 'X::Syntax::Missing', 'Missing block';
refused 'sub f( { }', 'X::Syntax::Missing', 'Missing block';
refused 'sub f($x { }', 'X::Syntax::Missing', 'Missing block';
refused 'method f( { }', 'X::Syntax::Missing', 'Missing block';
for ')', ']', '}' -> $closer {
    throws-like { EVAL "1 $closer" }, X::Syntax::Confused, message => /'Unexpected closing bracket'/,
        "1 $closer";
}

# A closure in a string is code.
refused '"a{ 1 + }b"', AdHoc, 'Missing required term after infix';

# Pragmas and versions.
throws-like { EVAL 'use strict 1' }, X::Pragma::NoArgs,
    message => "The 'strict' pragma does not take any arguments.", 'use strict 1';

# What looks like these is fine.
accepted '1 ?? 2 !! 3', 2;
accepted 'my $x = 1; $x += 2; $x', 3;
accepted '"a{ 1 + 1 }b"', 'a2b';
accepted '(time , 1).elems', 2;
accepted 'sub foo { 7 }; (foo, 1)', (7, 1);
accepted 'my $r = rand; 0 <= $r < 1', True;
accepted '5 !== 3', True;
accepted 'sub f($x, ) { $x }; f 4', 4;

# Where the unit's own errors and worries point.
sub complaint(Str $source) {
    my $file = $*TMPDIR.add("parser-refusals-{ $*PID }-{ $++ }.raku");
    LEAVE $file.unlink;
    $file.spurt: $source;
    my $proc = run $*EXECUTABLE, $file, :out, :err;
    $proc.out.slurp(:close);
    $proc.err.slurp(:close)
}

like complaint("my \$a = 1;\nsay \$nope;\n"), /"Variable '\$nope' is not declared" .* ':2'/, 'an undeclared variable has its line';
like complaint("use v7;\nsay 1;\n"), /'No compiler available for Raku v7'/, 'use v7';
refused 'sub f($x, { }', 'X::Syntax::Missing', 'Missing block';
refused 'sub f($x; { }', 'X::Syntax::Missing', 'Missing block';
like complaint("1;\n\n5 . 6;\n"), /'Unsupported use of .' .* ':3'/, 'an obsolete operator has its line';
with complaint("my \$x = 0777;\nmy \$y = 089;\nmy \$z = 0_7;\n") {
    like $_, /'Leading 0 has no meaning' .* "like, '0o777'"/, 'a leading 0 names the octal number';
    like $_, /'note that 89 is not a' \s+ 'valid octal number' .* ':2'/, '... or says it is none';
    unlike $_, /':3'/, '0_7 draws no worry';
}
like complaint("\n\nsay 1 ?? 2 : 3;\n"), /'Please use !! rather than :' .* ':3'/, 'a wrong ternary has its line';
