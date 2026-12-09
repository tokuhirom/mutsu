use Test;

# A subclass of a parameterized Hash is an object hash of that type (#20753).

plan 8;

enum E <A B>;
class W is Hash[Int, E] { }

my $w = W.new;
is $w.keyof, E, '.keyof is the parent type\'s key type';
is $w.of, Int, '.of is the parent type\'s value type';
$w.BIND-KEY(A, 2);
is $w{A}, 2, 'an enum key reads back through the subscript';
$w{B} = 3;
is $w{B}, 3, 'an enum key assigned through the subscript reads back';
isa-ok $w.keys.head, E, 'keys keep their type';

class V is Hash[Int] { }
is V.new.of, Int, 'a value-typed Hash parent types .of';

class P is Hash { }
is P.new.of, Mu, 'a plain Hash subclass answers .of';
is P.new.keyof, Str(Any), 'a plain Hash subclass answers .keyof';
