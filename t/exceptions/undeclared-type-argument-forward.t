use Test;

# #20084: rakudo resolves a type argument where it is written, so a type the
# unit declares further down is not visible yet: `class A { has Array[B] $.b };
# class B { }` is the compile-time "Undeclared routine" report. A forward stub
# declares the type, and a type is visible inside its own declaration.
# Expectations are rakudo 2026.11's.

plan 10;

sub compile-error(Str:D $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close);
    $proc.err.slurp(:close)
}

sub rejected(Str:D $code, Str:D $desc) {
    like compile-error($code), /'===SORRY!===' .* 'Undeclared routine:' \s+ 'B used at line 1'/, $desc;
}

sub accepted(Str:D $code, Str:D $desc) {
    is compile-error($code), '', $desc;
}

rejected 'class A { has Array[B] $.b }; class B { }', 'an attribute before the type';
rejected 'my Array[B] $x; class B { }', 'a variable before the type';
rejected 'sub f(Array[B] $x) { }; class B { }', 'a parameter before the type';
rejected 'class A { method m(--> Array[B]) { } }; class B { }', 'a return type before the type';
rejected 'class A { method m { my Array[B] $x } }; class B { }', 'inside a method body';

accepted 'class B { ... }; class A { has Array[B] $.b }; class B { }', 'a forward stub declares it';
accepted 'class B { }; my Array[B] $x', 'after the declaration';
accepted 'class A { has Array[A] $.next }', 'inside its own declaration';
accepted 'role R[::T] { has Array[T] $.x }', 'a type capture';

try EVAL 'my Array[B] $x; class B { }';
like $!.message, /'Undeclared routine:' \s+ 'B used at line 1'/, 'EVAL too';
