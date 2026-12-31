use Test;

plan 14;

# An array with an element type against types that name none, asked again and
# again: what is remembered for one array must not answer for another kind.

class N { }
role R { }
sub arr(@x --> Array) { @x }
sub lst(@x --> List) { @x }
sub hsh(@x --> Hash) { @x }
sub typed(@x --> Array[Int]) { @x }
my Int @i = 1, 2;
my N @n = N.new;
my @u = 1, 2;
my int @native = 1, 2;
my Int @shaped[2] = 1, 2;

for ^3 {
    arr(@i); arr(@n); arr(@u);
}
is arr(@i).^name, 'Array[Int]', '--> Array keeps a typed array';
is arr(@n).^name, 'Array[N]', 'of any element type';
dies-ok { hsh(@i) }, '--> Hash refuses it';
dies-ok { hsh(@i) }, 'a second time too';
is lst(@i).elems, 2, '--> List takes it';
dies-ok { arr(@native) }, 'a native array is no Array';
ok (^3).map({ @i ~~ Array }).all, 'smartmatch, repeated';
nok (^3).map({ @native ~~ Array }).any, 'a native one';
is typed(@i).elems, 2, '--> Array[Int]';
dies-ok { typed(@n) }, 'refuses another element type';
nok (^3).map({ @i ~~ R }).any, 'a role it does not do';
ok (@i but R) ~~ R, 'and one mixed in';
{
    my class Array { }
    nok (^3).map({ @i ~~ Array }).any, 'a class of the same name is another type';
}
ok @i ~~ Array, 'but only in its scope';
