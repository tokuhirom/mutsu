use Test;

# A native value passed as an argument ranks a native candidate first (#23866):
# an element of a natively typed array, and native arithmetic.

plan 34;

multi b(int $) { 'int' }
multi b(Int $) { 'Int' }
multi b(num $) { 'num' }
multi b(Num $) { 'Num' }
multi s(str $) { 'str' }
multi s(Str $) { 'Str' }

my int  $u = 1;
my int  $v = 2;
my num  $f = 1e0;
my str  $z = 'a';
my uint $q = 3;
my byte $y = 3;
my Int  $B = 5;
my $i = 1;

my int @a = 1, 2;
my num @n = 1e0, 2e0;
my str @s = <a b>;
my int @m[2;2] = (1, 2), (3, 4);
my Int @o = 1, 2;

is b(@a[0]), 'int', 'an element of an int array';
is b(@a[$i]), 'int', 'at a variable index';
is b(@a[$i + 0]), 'int', 'at a computed index';
is b(@a[*-1]), 'int', 'from the end';
is b(@m[1;1]), 'int', 'of a shaped array';
is b(@n[0]), 'num', 'an element of a num array';
is s(@s[0]), 'str', 'an element of a str array';
is b(@o[0]), 'Int', 'an element of an Int array is boxed';
is b(@a[0] = 5), 'Int', 'an assignment to an element is boxed';
is b(@a[0]++), 'Int', 'and so is a step';
is floor(@n[0]).^name, 'Num', 'floor of a native num element is a Num';

is b($u - 1), 'int', 'int - literal';
is b(1 + $u), 'int', 'literal + int';
is b($u * $v), 'int', 'int * int';
is b($u div 2), 'int', 'int div literal';
is b($u % 2), 'int', 'int % literal';
is b($u ** 2), 'int', 'int ** literal';
is b($u +| 1), 'int', 'int +| literal';
is b($u +& $v), 'int', 'int +& int';
is b($u +< 1), 'int', 'int +< literal';
is b(($u + 1) * 2), 'int', 'a nested operation';
is b(-$u), 'Int', 'a negated int is boxed';
is b(($u)), 'int', 'a parenthesized variable';
is b($f + 1e0), 'num', 'num + literal';
is b($f * $f), 'num', 'num * num';
is b(-$f), 'Num', 'a negated num is boxed';
is s($z ~ 'b'), 'Str', 'str ~ literal is boxed';

is b($u + $B), 'Int', 'int + Int is boxed';
is b($u + $i), 'Int', 'int + an untyped variable is boxed';
is b($y + 1), 'Int', 'byte + literal is boxed';
is b($u - $q), 'Int', 'int - uint is boxed';
is b($f + 1), 'Num', 'num + an integer literal is boxed';
is b($f / 2e0), 'Num', 'num / num is boxed';
is b(+$u), 'Int', 'prefix + is boxed';
