use Test;

# A bind that the compiler of an `EVAL` refuses, and a method it sees twice,
# are compile errors: the exception does `X::Comp` beside its own class.

plan 17;

sub refused(Str $code) {
    try EVAL $code;
    $!
}

for '3 := 4',                                   X::Bind,
    'my $x; $x + 1 := 3',                       X::Bind,
    'my $x = 1; $x.Int := 3',                   X::Bind,
    'my $x = 1; say ($x.a.b := 3)',             X::Bind,
    'class C { method m { self.x := 3 } }',     X::Bind,
    'class A { method m {}; method m {} }',     X::Method::Duplicate
-> $code, \type {
    my $error = refused($code);
    isa-ok $error, type, "$code: the class";
    ok $error ~~ X::Comp, "$code: X::Comp";
}

{
    my $constant = 1;
    try EVAL 'constant c = 1; c := 3';
    ok $! ~~ X::Comp, 'a bind to a constant';
}

class B { }
try { B.^add_method('m', method { }); B.^add_method('m', method { }) }
isa-ok $!, X::Method::Duplicate, 'a method added twice at run time';
nok $! ~~ X::Comp, 'is no compile error';
is refused('3 := 4').message, 'Cannot use bind operator with this left-hand side', 'the message is unchanged';
is refused("\n3 := 4").line, 2, 'so is the line';
