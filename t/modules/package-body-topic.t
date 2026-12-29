# The body of a package shares `$_` and `$/` with the code around it, also when
# nothing has set them before (#25252). No `use Test`: loading it could set them.
say "1..5";
class A { $_ = 4 };
say $_ eqv 4 ?? "ok 1 - a class" !! "not ok 1 - a class";
sub f { module M { "ab" ~~ /b/ }; $/ }
say f() eq "b" ?? "ok 2 - `\$/` of a module" !! "not ok 2 - `\$/` of a module";
$_ = 3;
module N { $_ = 5 };
say $_ eqv 5 ?? "ok 3 - a module over a set topic" !! "not ok 3 - a module over a set topic";
class B { for 7 { my $x = $_ } };
say $_ eqv 5 ?? "ok 4 - a loop in the body keeps its own" !! "not ok 4 - a loop in the body keeps its own";
sub g { package P { $_ = 6 }; $_ }
say g() eqv 6 ?? "ok 5 - in a routine" !! "not ok 5 - in a routine";
