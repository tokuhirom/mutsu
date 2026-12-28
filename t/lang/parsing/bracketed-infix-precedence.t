use v6;
use Test;

# An infix in brackets keeps the precedence and the associativity of the infix
# itself.

plan 16;

is 2 [**] 3 [**] 2, 512, '[**] is right associative';
is (1 [~] 2 == 12), True, '[~] binds tighter than ==';
is (1 [+] 2 [*] 3), 7, '[*] binds tighter than [+]';
is (2 [*] 3 [+] 1), 7, '... on the left too';
is (10 [-] 3 [-] 2), 5, '[-] is left associative';
is (1 [∈] (1, 2) [∪] (3,)), True, '[∪] binds tighter than [∈]';
is (1 [<] 2 [<] 3), True, '[<] chains';
is (3 [<] 2 [<] 5), False, '... and a link may fail';
is (0 [||] 5 [&&] 6), 6, '[&&] binds tighter than [||]';
is ((* + 1) [∘] (* * 2))(5), 11, '[∘] composes';
is (1 [!==] 2), True, 'a negated comparison in brackets';
is (4 [R-] 10 [*] 2), 16, 'a meta operator in brackets';
is (1, 2 [Z+] 3, 4).join(","), "4,6", '[Z+] is a list infix';
sub foo(*@a) { "got @a[]" }
is (foo [+] 1, 2), "got 3", 'a reduction is still an argument';

{
    my $x = 0 [or] 2;
    is $x, 0, '[or] is looser than an assignment';
    is (0 [or] 2 [and] 3), 3, '... and [and] binds tighter than [or]';
}
