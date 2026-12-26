use Test;

# `does R[|(1, 2)]` spreads the list over the parameters of the role.

plan 11;

role Two[$a, $b] { method both { "$a-$b" } }
role Named[$a, :$b] { method both { "$a-$b" } }
role Slurpy[*@a, *%h] { method all { @a.join(',') ~ '/' ~ %h.sort.map({ .key ~ .value }).join(',') } }
role Type[::T] { method type { T } }

class A does Two[|(1, 2)] { }
is A.new.both, '1-2', 'a list';
class B does Two[|<x y>] { }
is B.new.both, 'x-y', 'a word list';
class C does Named[|\(1, :b(2))] { }
is C.new.both, '1-2', 'a capture with a named argument';
class D does Named[1, |{ b => 3 }] { }
is D.new.both, '1-3', 'a hash';
class E does Slurpy[0, |(1, 2), :y(3), |%(:z(4))] { }
is E.new.all, '0,1,2/y3,z4', 'among other arguments';
class F does Type[|(Int,)] { }
is F.new.type, Int, 'a type';
constant PAIR = (5, 6);
class G does Two[|PAIR] { }
is G.new.both, '5-6', 'a constant';

class H { also does Two[|(1, 2)] }
is H.new.both, '1-2', 'also does';
role Mid does Two[|(3, 4)] { }
class I does Mid { }
is I.new.both, '3-4', 'a role that does the role';
class J is Two[|(1, 2)] { }
is J.new.both, '1-2', 'is';

is A.^roles[0].^name, 'Two[Int,Int]', 'the name of the role shows every argument';
