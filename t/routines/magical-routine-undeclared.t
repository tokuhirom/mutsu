use Test;

# `&?ROUTINE` outside a routine is an undeclared routine at compile time.

plan 14;

sub outcome($code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ($out, so $err.contains("Undeclared routine:\n    ROUTINE used at line 1"));
}

for 'the mainline'   => 'say 1; say &?ROUTINE',
    'a block'        => 'say 1; { &?ROUTINE.say }',
    'a pointy block' => 'say 1; (-> $x, $y { &?ROUTINE.say })(1, 2)',
    'a loop'         => 'say 1; for 1 { &?ROUTINE.say }',
    'a class body'   => 'say 1; class A { &?ROUTINE.say }',
    'a regex'        => 'say 1; "a" ~~ /a { &?ROUTINE.say }/' {
    is-deeply outcome(.value), ('', True), "in {.key}";
}

is (sub f { &?ROUTINE.name })(), 'f', 'in a sub';
is (sub g($x) { &?ROUTINE.name })(1), 'g', 'in a sub with a parameter';
is (sub h { -> { &?ROUTINE.name }() })(), 'h', 'in a pointy block of a sub';
my class A { method m { &?ROUTINE.name }; has $.x = &?ROUTINE }
is A.m, 'm', 'in a method';
lives-ok { A.new }, 'in the default of an attribute';
my regex r { a { is &?ROUTINE.name, 'r', 'in a named regex' } }
ok 'a' ~~ /<r>/, 'the regex matches';
throws-like { EVAL '-> $x { &?ROUTINE }' }, X::Undeclared::Symbols, 'in a pointy block of an EVAL';
