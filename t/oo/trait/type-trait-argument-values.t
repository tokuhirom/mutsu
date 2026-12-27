use Test;

# What `is repr(...)` and a routine's `is DEPRECATED(...)` take as an argument.

plan 19;

sub report($code) {
    run($*EXECUTABLE, '-e', $code, :out, :err).err.slurp(:close).lines.join('|')
}

{
    constant Known = "CPointer";
    sub named { "CPointer" }
    class OfConstant is repr(Known) { }
    class OfCall is repr(named()) { }
    class OfWord is repr(<CPointer>) { }
    class OfQuote is repr(q{CPointer}) { }
    class InParentheses is repr(("CPointer")) { }
    is OfConstant.REPR, 'CPointer', 'a constant names the representation';
    is OfCall.REPR, 'CPointer', '... and so does a call';
    is OfWord.REPR, 'CPointer', '... a word';
    is OfQuote.REPR, 'CPointer', '... another quote';
    is InParentheses.REPR, 'CPointer', '... a string in parentheses';
}
like report('class A is repr("cpointer".tc) { }'), /'Lookup by name of unknown REPR: Cpointer'/,
    'a computed name has to exist';
like report('constant R = "Foo"; class A is repr(R) { }'), /'Lookup by name of unknown REPR: Foo'/,
    '... as does that of a constant';

for '5' => 'Int (5)', 'Int' => 'Int (Int)', '3.5' => 'Rat (3.5)', 'Nil' => 'Nil (Nil)',
    ':a' => 'Pair (:a)', '<CPointer Foo>' => 'List (("CPointer", "Foo"))' {
    like report("class A is repr({.key}) \{ \}"),
        /"Type check failed in binding to parameter '\$repr'; expected Str but got $(.value)"/,
        "is repr({.key})";
}

for 'sub f is DEPRECATED(die "boom") { }', 'class C { method f is DEPRECATED(die "boom") { } }',
    'multi sub f is DEPRECATED(die "boom") { }' {
    my $error = report($_ ~ '; note "ran"');
    like $error, /'boom|at -e:1|' .* '<HERE>f is DEPRECATED'/, "$_ dies while it compiles";
}

{
    sub reason { "a " ~ "reason" }
    sub f is DEPRECATED(reason()) { 1 }
    class C { method m is DEPRECATED("") { 2 } }
    is f(), 1, 'a computed reason';
    is C.m, 2, 'an empty reason of a method';
    like Deprecation.report, /'Please use a reason instead'/, '... reported';
}
