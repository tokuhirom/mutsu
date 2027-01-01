use Test;
plan 6;
constant $c = 10;
sub fails(&f, $name) { try f(); is "$!.^name(): $!.message()", 'X::AdHoc: Cannot assign to an immutable value', $name }
fails { $c += 3 }, 'OP= on a constant';
fails { $c = 3 }, '= on a constant';
sub f { $c ~= 'x' }
fails &f, 'in a sub';
module M { constant $d = 1; our sub g { $d += 1 }; for 1 { our sub h { $d min= 0 } } }
fails &M::g, 'in the module of the constant';
fails &M::h, 'in a loop of the module';
class A { constant $e = 1; method m { $e x= 2 } }
fails { A.m }, 'in a method';
