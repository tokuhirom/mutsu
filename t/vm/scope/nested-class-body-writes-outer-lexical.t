use Test;

# A statement in a class body nested in another package body names the
# declaring scope's lexicals as lexicals, as a statement of the outer body
# does: assigning to `@n` writes the program's `my @n`, not a new package
# variable `@A::N::n`. So does the replay of a parse-time `BEGIN` there
# (#21002). Checked against rakudo.

plan 6;

my @a;
class A { class N { @a = 1, 2 } }
is-deeply @a, [1, 2], 'an array assigned in a class nested in a class';

my %h;
class B { class N { %h = a => 1 } }
is-deeply %h, {a => 1}, 'a hash';

my @l;
class C { my class N { @l = 3, 4 } }
is-deeply @l, [3, 4], 'from a lexical class';

my @deep;
class D { class E { class F { @deep = 5 } } }
is-deeply @deep, [5], 'three levels down';

my @b;
class G { class N { BEGIN @b.push: 1 } }
is-deeply @b, [1], 'a parse-time BEGIN of the nested class';

my @p;
package P { class N { @p = 6, 7 } }
is-deeply @p, [6, 7], 'a class nested in a package';
