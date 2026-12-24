use Test;

# A declaration typed by a name nothing declares stops the compile, wherever it
# stands (#23416): mutsu refused `my Foo $x` only when it ran, and accepted
# `my Foo @x` or one in a block that does not run.

sub refusal($code) {
    my $*RAN = 0;
    try EVAL '$*RAN = 1; ' ~ $code;
    $*RAN ?? 'ran' !! $! ?? $!.message !! 'no error'
}

sub refused($code, $message) {
    is refusal($code), $message, $code;
}

refused 'my Zorkish $x',              "Type 'Zorkish' is not declared\nMalformed my";
refused 'my Zorkish @x',              "Type 'Zorkish' is not declared\nMalformed my";
refused 'my Zorkish %x',              "Type 'Zorkish' is not declared\nMalformed my";
refused 'our Zorkish $x',             "Type 'Zorkish' is not declared\nMalformed our";
refused 'state Zorkish $x = 1',       "Type 'Zorkish' is not declared\nMalformed state";
refused 'my Zorkish:D $x = 1',        "Type 'Zorkish:D' is not declared\nMalformed my";
refused 'my Zorkish() $x',            "Type 'Zorkish' is not declared\nMalformed my";
refused 'my Zorkish::Quuxly $x',         "Type 'Zorkish::Quuxly' is not declared\nMalformed my";
refused 'my Zorkish ($x, $y)',        "Type 'Zorkish' is not declared\nMalformed my";
refused 'my Zorkish \x = 1',          "Type 'Zorkish' is not declared\nMalformed my";
refused 'my Zorkish $x .= new',       "Type 'Zorkish' is not declared\nMalformed my";
refused 'if 0 { my Zorkish $x }',     "Type 'Zorkish' is not declared\nMalformed my";
refused 'my sub f { my Zorkish $x }', "Type 'Zorkish' is not declared\nMalformed my";
refused 'my class C1 { has Zorkish $.x }',   "Type 'Zorkish' is not declared\nMalformed has";
refused 'my class C2 { has Zorkish:D $.x = 1 }', "Type 'Zorkish:D' is not declared\nMalformed has";
refused 'my class C3 { method m { my Zorkish $x } }', "Type 'Zorkish' is not declared\nMalformed my";
refused 'my role R1 { has Zorkish @.x }',    "Type 'Zorkish' is not declared\nMalformed has";
refused 'my Junctoin $x',
    "Type 'Junctoin' is not declared. Did you mean 'Junction'?\nMalformed my";
refused 'my subset S2 of Zorkish', "Invalid typename 'Zorkish'";
refused 'my $x of Zorkish',           "Invalid typename 'Zorkish'";
refused 'my %h{Zorkish}',
    "Invalid hash shape; type expected\nUndeclared routine:\n    Zorkish used at line 1\n";
refused 'my class C4 { has %.h{Zorkish} }',
    "Invalid hash shape; type expected\nUndeclared routine:\n    Zorkish used at line 1\n";

# The type of a parameter, whatever the signature belongs to.
for '-> Zorkish $x { }', 'for 1 -> Zorkish $x { }', 'if 1 -> Zorkish $x { }',
    '-> Zorkish @x { }', '-> Zorkish { }', '-> $x (Zorkish $y) { }',
    'my $s = sub (Zorkish $x) { }', 'my class D1 { method m(Zorkish $x) { } }',
    'my class D2 { method m(Zorkish $self: ) { } }', 'my role D3[Zorkish $x] { }',
    'my class D8 { method m(Zorkish: ) { } }', 'my $s = :(Zorkish $x)', ':(Int $x, Zorkish $y)' -> $code {
    refused $code, "Invalid typename 'Zorkish' in parameter declaration.";
}
refused 'my class D4 { method m(Zorkish:D $x) { } }',
    "Invalid typename 'Zorkish:D' in parameter declaration.";
refused 'my class D5 { method m(Tardigrade $x) { } }; my class Tardigrade { }',
    "Invalid typename 'Tardigrade' in parameter declaration.";
refused 'my class D6 { method m(--> Zorkish) { } }', "Type 'Zorkish' is not declared";

# A type is visible from its declaration to the end of its scope.
refused 'my Late1 $x; my class Late1 { }', "Type 'Late1' is not declared\nMalformed my";
refused '{ my class Wibbly { } }; my Wibbly $x', "Type 'Wibbly' is not declared\nMalformed my";
refused 'my package P1 { class Wobbly { } }; my Wobbly $x',
    "Type 'Wobbly' is not declared\nMalformed my";

sub accepted($code) {
    try EVAL $code;
    nok $!, $code or diag $!.message;
}

accepted 'my class Ok1 { has Ok1 $.x; method m { my Ok1 $y } }; my Ok1 $z';
accepted 'my class Ok2 { ... }; my Ok2 $x; my class Ok2 { }';
accepted 'my package P2 { our class Wubbly { has Wubbly $.x } }; my P2::Wubbly $x';
accepted '{ our class Wabbly { } }; my Wabbly $x';
accepted 'my enum E1 <e1a e1b>; my E1 $x';
accepted 'my subset S1 of Int; my S1 $x; my S1 @y; my %h{S1}';
accepted 'my constant T1 = Int; my T1 $x';
accepted 'my role R2[::T] { has T $.x; method m { my T $y } }';
accepted 'my sub f(::T $x) { my T $y = $x }; f(1)';
accepted 'my sub f(@a (::T $x)) { my T $y = $x }; f([1])';
accepted '-> ::T $x { my T $y = $x }(1)';
accepted 'my ::T $x; my Int(Str) $z = "3"';
accepted 'my int $a; my num32 @b; my Array[Int] $c; my Array of Int $d; my CORE::Int $e';

accepted 'my constant K1 = 3; my enum E2 <e2a>; -> K1, e2a, True, Inf, 42, "s" { }; -> E2 $x { }';
accepted 'my class D7 { method m(D7 $x --> D7) { }; method n(--> Nil) { }; method o(--> 42) { }; method p(--> pi) { } }; -> e { }; -> τ { }';
accepted 'my class D9 { }; :(::T $x, T $y, D9 $z)';
accepted 'my sub f(\T) { my T $x }';

my class Outer { }
accepted 'my Outer $x; my Outer:U @y';
sub outer(::T $x) { try EVAL 'my T $y = $x; 1' }
sub nested(@a (::T $x)) { my T $y = $x; T }
is-deeply nested([1]), Int, 'a type capture of a nested signature';
is outer(1), 1, 'a type capture of the calling routine';

my $error = do { try EVAL 'my Zorkish $x'; $! };
isa-ok $error, X::Comp::Group;
isa-ok $error.sorrows[0], X::Undeclared;
is $error.sorrows[0].symbol, 'Zorkish', 'the sorrow names the type';
isa-ok $error.panic, X::Syntax::Malformed;
is $error.panic.what, 'my', 'the panic names the declarator';

{
    use experimental :rakuast;
    try 'my Zorkish $x'.AST;
    is $!.message, "Type 'Zorkish' is not declared\nMalformed my", 'Str.AST refuses it too';
}

for 'anon $x', 'anon Int $x = 3', 'anon @x' -> $code {
    refused $code, "Cannot use 'anon' with variable declaration";
}

{
    # What a `use` imports into a block is known only once it ran.
    use lib 't/lib';
    use UnitModuleExportSub;
    my MyAlias $x = 5;
    is $x, 5, 'a type an EXPORT hook imports into the block';
}

done-testing;
