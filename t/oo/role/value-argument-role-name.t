use Test;

# A role parameterized with a value is named after the value's type, and keeps
# its identity (#23445).

plan 20;

role R[$c = 1] { method c { $c } }
class K is R[4] { }
class L is R[5] { }

is K.^mro.gist, '((K) (R[Int]) (Any) (Mu))', 'the parent is R[Int]';
is K.^mro[1].^name, 'R[Int]', '.^name';
is K.^mro[1].raku, 'R[Int]', '.raku';
is K.c, 4, 'the argument is kept';
is L.c, 5, '... by each class';
nok K.^mro[1] === L.^mro[1], 'R[4] and R[5] are two types';
ok K ~~ R[4], 'a class matches its parent';
is K.^parents.gist, '((R[Int]))', '.^parents';

class S is R["a"] { }
is S.^mro[1].^name, 'R[Str]', 'a string argument';
is S.c, 'a', '... is kept';

role Two[$a, $b] { }
class T is Two[4, "x"] { }
is T.^mro[1].^name, 'Two[Int,Str]', 'two arguments';

role A[@a] { }
class U is A[[1, 2]] { }
is U.^mro[1].^name, 'A[Array]', 'an array argument';

class D does R[4] { }
is D.^roles.gist, '((R[Int]))', '.^roles';
is D.c, 4, 'a composed role keeps its argument';

my $pun = R[4].new;
is $pun.^name, 'R[Int]', 'the name of an instance';
is $pun.raku, 'R[Int].new', '... and its .raku';
throws-like { $pun.nosuch }, X::Method::NotFound, message => /"'R[Int]'"/, '... and an error about it';

class N is R { }
is N.^mro[1].^name, 'R', 'a role with its defaults keeps its own name';
role F[:$a] { }
class V is F[:a] { }
is V.^mro[1].^name, 'F', 'a named argument is no part of the name';
class W does F[:!a] { }
is W.^roles.gist, '((F))', '... of a composed role either';
