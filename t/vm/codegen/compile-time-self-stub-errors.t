use Test;

# Errors rakudo gives while it compiles, so that nothing of the unit runs
# (#24281).

plan 6;

my $*RAN;

sub refused(Str $code, $type, Str $what) {
    $*RAN = False;
    throws-like { EVAL '$*RAN = True; ' ~ $code }, $type, $what;
    nok $*RAN, "... before the program runs";
}

sub accepted(Str $code, Str $what) {
    lives-ok { EVAL $code }, $what;
}

subtest 'self where no object is' => {
    plan 20;
    my \error = X::Syntax::Self::WithoutObject;
    refused 'class SA { say self }', error, 'in a class body';
    refused 'class SB { my $x = { self } }', error, 'in a closure of a class body';
    refused 'sub sc { self }', error, 'in a routine';
    refused 'class SD { sub f { self } }', error, 'in a routine of a class';
    refused 'role SE { say self }', error, 'in a role body';
    refused 'my $f = -> { self }', error, 'in a pointy block';
    refused 'class SF { my $.a = self }', error, 'in the initializer of a class attribute';
    refused 'class SG { say self.x }', error, 'as an invocant';
    refused 'class SH { has $.a where { self } }', error, 'in the where of an attribute';
    refused 'class SI { has $.a is default(self) }', error, 'in is default';
}

subtest 'self where an object is' => {
    plan 9;
    accepted 'class TA { has $.a = self }', 'an attribute initializer';
    accepted 'class TB { method m($a = self) { sub f { self } } }', 'a method';
    accepted 'class TC { my $c = method { self } }', 'a method literal';
    accepted 'grammar TD { token TOP { a { self } } }', 'a token';
    accepted 'my regex te { a { self } }', 'a regex outside of a class';
    accepted 'class TF { method m { class TG { my $x = self } } }', 'a class in a method';
    accepted 'my \self = 4; self', 'a term self';
    accepted '-> \self { self }(3)', 'a parameter self';
    my class Runs { method m { EVAL 'self' } }
    isa-ok Runs.new.m, Runs, 'an EVAL in a method';
}

subtest 'a stub nothing defines' => {
    plan 10;
    # In a program of its own: an EVAL is judged after it ran.
    sub output(Str $code) {
        my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
        my $err = $proc.err.slurp(:close);
        ($proc.out.slurp(:close), $err)
    }
    for 'class A { ... }', 'grammar A { ... }', 'module A { ... }',
        '{ class A { ??? } }', 'sub f { class A { ... } }' -> $stub {
        my ($out, $err) = output "$stub; say 1";
        ok $out eq '' && $err.contains('stubbed but not defined'), $stub;
    }
    is output('class A { ... }; class A { }; say 1')[0].chomp, '1', 'defined later';
    is output('package P { class A { ... } }; class P::A { }; say 1')[0].chomp, '1',
        'defined by its full name';
    like output('class WA { ... }; class WB is WA { }; say 1')[1], /'composed yet'/,
        'a class of a stub has its own error';
    is output('role R { ... }; say 1')[0].chomp, '1', 'a role';
    is output('class A { ... }; { class A { } }; say 1')[0].chomp, '1', 'defined in a block';
}

subtest 'a class that is its own parent' => {
    plan 3;
    refused 'class UA is UA { }', X::Inheritance::SelfInherit, 'is refused';
    accepted 'class UB { }; { my class UB is UB { } }', 'an outer class of the name';
}

subtest 'an argument for a routine that takes none' => {
    plan 12;
    refused 'sub va { }; va(1)', X::TypeCheck::Argument, 'no signature';
    refused 'sub vb() { }; vb(1)', X::TypeCheck::Argument, 'an empty signature';
    refused 'multi vc { }; vc(1)', X::TypeCheck::Argument, 'a multi';
    is EVAL('sub vd { @_ }; vd(1)').elems, 1, '@_ takes it';
    is EVAL('sub ve { $^a }; ve(1)'), 1, 'a placeholder takes it';
    is EVAL('sub vf { "@_[]" }; vf(1)'), '1', '@_ in a string';
    is EVAL('multi vg { 1 }; multi vg($x) { 2 }; vg(1)'), 2, 'another candidate';
    is EVAL('sub vh { 5 }; vh()'), 5, 'a call without arguments';
    is EVAL('sub vi { "a7" ~~ /@_/ ?? 1 !! 0 }; vi("7")'), 1, '@_ in a regex';
}

subtest 'proceed without a when clause' => {
    plan 5;
    throws-like { proceed }, X::ControlFlow, message => 'proceed without when clause';
    my $seen = '';
    given 5 {
        when Int { $seen ~= 'a'; proceed }
        default { $seen ~= 'b' }
    }
    is $seen, 'ab', 'in one, it goes on';
    $seen = '';
    given 5 {
        when Int { 1 and proceed; $seen ~= 'a' }
        default { $seen ~= 'b' }
    }
    is $seen, 'b', 'as an operand';
    try proceed;
    isa-ok $!, X::ControlFlow, 'caught by try';
    is $!.message, 'proceed without when clause', 'and its message';
}
