use Test;

# A subset or package declaration answers its type, as a class does (#23735).

plan 16;

is (my subset A1 where 'a' | 'b').^name, 'A1', 'a subset in parentheses';
is (subset A2 of Int where 3).^name, 'A2', 'one without a scope';
is (package A3 { }).^name, 'A3', 'a package';
is (my module A4 { }).^name, 'A4', 'a module';
is do { subset A5 of Int }.^name, 'A5', 'the last statement of a do block';
is do { package A6 { } }.^name, 'A6', 'and a package there';

sub f { my subset B1 of Int }
is f.^name, 'B1', 'the last statement of a sub';
sub g { my package B2 { } }
is g.^name, 'B2', 'and a package there';
class C { method m { my subset B3 of Int } }
ok 3 ~~ C.m, 'of a method';
is (-> { my subset B4 of Int })().^name, 'B4', 'of a block';
my $x = do if 1 { my subset B5 of Int };
is $x.^name, 'B5', 'of an if';
sub h { CATCH { default { } }; my subset B6 of Int }
is h.^name, 'B6', 'of a sub with a CATCH';

use MONKEY-SEE-NO-EVAL;
is EVAL('subset D1 of Int').^name, 'D1', 'of an EVAL';
ok 3 ~~ EVAL('my subset D2 of Int where 3'), 'and it checks values';

# A qualified name inside a package.
module Holder {
    is (package Foo::Bar { }).^name, 'Holder::Foo::Bar', 'a qualified package in a module';
    is (subset Foo::Port of Int).^name, 'Holder::Foo::Port', 'a qualified subset in a module';
}
