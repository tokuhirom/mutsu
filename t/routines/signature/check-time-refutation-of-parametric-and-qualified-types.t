use Test;

# rakudo refuses, while it compiles, a call whose argument no parameterized
# role and no type of a package takes (#25190).

plan 19;

sub refused(Str $program, Str $call, Str $signature) {
    my $proc = run $*EXECUTABLE, '-e', 'say "ran"; ' ~ $program, :out, :err;
    my $out = $proc.out.slurp(:close);
    my $err = $proc.err.slurp(:close);
    ok $out eq '' && $err.contains("Calling $call will never work with declared signature $signature"),
        "$call: $program";
}

refused 'role R[::T] { }; sub f(R[Int] $x) { }; f(1)', 'f(Int)', '(R[Int] $x)';
refused 'role R[::T] { }; sub f(R[Int] $x) { }; f("a")', 'f(Str)', '(R[Int] $x)';
refused 'role R[::T] { }; sub f(R[Int] $x) { }; f(Int)', 'f(Int)', '(R[Int] $x)';
refused 'role R[::T] { }; sub f(R $x) { }; f(1)', 'f(Int)', '(R $x)';
refused 'role R[::T] { }; class A { }; sub f(R[Int] $x) { }; f(A)', 'f(A)', '(R[Int] $x)';
refused 'module M { class C { } }; sub f(M::C $x) { }; f(3.5)', 'f(Rat)', '(M::C $x)';
refused 'module M { module N { class C { } } }; sub f(M::N::C $x) { }; f("x")', 'f(Str)', '(M::N::C $x)';
refused 'class C { }; module M { class C { } }; sub f(M::C $x) { }; f(3)', 'f(Int)', '(M::C $x)';
refused 'module A { class C { } }; module B { class C { } }; sub f(B::C $x) { }; f(3)', 'f(Int)', '(B::C $x)';
refused 'module M { module N { class C { } }; sub f(N::C $x) { }; f(3) }', 'f(Int)', '(M::N::C $x)';
refused 'module M { module N { class C { } }; sub f(N::C $x) { }; { f("x") } }', 'f(Str)', '(M::N::C $x)';

role R[::T] { }
class A does R[Int] { }
sub takes-role(R $x) { $x.^name }
sub takes-int-role(R[Int] $x) { $x.^name }
is takes-role(A), 'A', 'a class that does the role binds';
is takes-int-role(A), 'A', 'also with its argument';
is takes-int-role(A.new), 'A', 'and its instance';
is takes-int-role(R[Int]), 'R[Int]', 'the parameterized role itself binds';

module M { class C { }; role D { }; subset S of Int; our sub own(M::C $x) { $x.^name }; our sub call { own(C) } }
class Kid is M::C does M::D { }
sub takes-class(M::C $x) { $x.^name }
sub takes-module-role(M::D $x) { $x.^name }
sub takes-subset(M::S $x) { $x }
is M::call(), 'M::C', 'a type by its own name binds to its qualified one';
is takes-class(Kid), 'Kid', 'so does a child class';
is takes-module-role(Kid), 'Kid', 'and a class that does the role';
is takes-subset(1), 1, 'a subset is left to the binder';
