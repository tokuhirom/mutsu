use Test;

# rakudo takes a name that nothing declares for a routine, so what follows the
# name is its argument: the block of the statement (`if A::B { }`), or an infix,
# which no argument starts with (#25208).

plan 8;

sub message($code) {
    my $program = $*TMPDIR.add("undeclared-name-{$*PID}-{(^2**32).pick}.raku");
    LEAVE $program.unlink;
    $program.spurt($code ~ "\n");
    my $proc = run $*EXECUTABLE, $program, :out, :err;
    my $err = $proc.err.slurp(:close);
    $proc.out.slurp(:close) ~ $err
}

my $hint = "(or perhaps it's a class that's not declared or available in this scope?)";

subtest 'a qualified name takes the block of the statement' => {
    my @headers = 'if A::B', 'unless A::B', 'while A::B', 'for A::B', 'given A::B',
        'with A::B', 'if 1 && A::B', 'if !A::B', 'for 1, A::B';
    plan 2 * @headers;
    for @headers -> $header {
        my $message = message "$header \{ 1 }";
        ok $message.contains("Function 'A::B' needs parens to avoid gobbling block $hint"), "$header: the name";
        ok $message.contains("Missing block (apparently claimed by 'A::B')"), "$header: the block";
    }
}

subtest 'a name that is declared later takes it too' => {
    my @programs = 'if foo { 1 }; sub foo { }', 'for Foo { 1 }; class Foo { }',
        'for Kk { 1 }; constant Kk = 2';
    plan +@programs;
    ok message($_).contains('needs parens to avoid gobbling block'), $_ for @programs;
}

subtest 'the hint about a class' => {
    plan 3;
    nok message('if DEBUG { 1 }').contains('perhaps'), 'none for a name in capitals';
    nok message('if foo { 1 }').contains('perhaps'), 'none for one in lower case';
    ok message('if Debug { 1 }').contains('perhaps'), 'given for a mixed one';
}

subtest 'a second block is the one of the statement' => {
    plan 2;
    ok message('if A::B { 1 } { 2 }').contains("Could not find symbol '&B' in 'GLOBAL::A'"), 'qualified';
    ok message('if foo { 1 } or 1 { 1 }').contains('foo used at line 1'), 'an operator between them';
}

subtest 'an infix behind the name' => {
    plan 4;
    ok message('say A::B == 5').contains('found infix == instead'), '==';
    ok message('my %h = A::B => 5').contains('found infix => instead'), '=>';
    ok message('say A::B eq 5').contains('eq used at line 1'), 'eq is a further routine';
    ok message('my $x = A::B ?? 1 !! 2').contains('Expected a term, but found either infix ??'), '??';
}

subtest 'a type that is not there' => {
    plan 2;
    ok message('say ::A').contains("No such symbol 'A'"), '::A';
    ok message('say ::A::B').contains("No such symbol 'A::B'"), '::A::B';
}

subtest 'declared names leave the block to the statement' => {
    plan 11;
    my package P { our constant D = 1; class C { }; enum E <x y>; our $v = 1 }
    if P::D { pass 'a constant of a package' }
    for P::C { pass 'a class of a package' }
    for P::E::x { pass 'a value of an enum of a package' }
    given P { pass 'a package' }
    class Q1::R1 { }
    for Q1 { pass 'the package of a class' }
    if Bool::True { pass 'a value of a core enum' }
    for IO::Path { pass 'a core type' }
    given P::D { pass 'given' }
    if P::D == 1 { pass 'an infix behind a constant' }
    my \sigilless = 1;
    if sigilless { pass 'a name without a sigil' }
    for GLOBAL { pass 'GLOBAL' }
}

subtest 'EVAL sees the names of its caller' => {
    plan 2;
    my enum Color <red green>;
    class Shape { }
    is EVAL('do if green { 1 }'), 1, 'the value of an enum';
    is EVAL('do given Shape { 3 }'), 3, 'a class';
}
