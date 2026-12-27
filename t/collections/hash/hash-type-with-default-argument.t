use v6;
use Test;

# `Hash[of, keyof, default]`: the third argument is the type a missing key
# answers, and part of the hash's type where it is not the value type.

plan 44;

is Hash[Int,Str,Any].^name, 'Hash[Int,Str,Any]', 'the name';
is Hash[Int,Str,Int].^name, 'Hash[Int,Str]', 'the value type itself is no part of it';
is Hash[Int:D,Str,Int].^name, 'Hash[Int:D,Str,Int]', 'a definite value type is another type';
is Hash[Int(),Str,Int].^name, 'Hash[Int(Any),Str]', 'a coercion defaults to its target';
is Hash[Int,Str,5].^name, 'Hash[Int,Str,Int]', 'a value stands for its type';
is Hash[Int,Str(),Any].^name, 'Hash[Int,Str(Any),Any]', 'with the key type of a plain hash';
is Hash[Int,Str()].^name, 'Hash[Int]', 'which is left out alone';
is Hash[Mu,Str(),Any].^name, 'Hash', 'the plain Hash';
is Hash.^parameterize(Int, Str, Any).^name, 'Hash[Int,Str,Any]', '.^parameterize';
is Hash.^parameterize(Mu, Str(), Any).^name, 'Hash', '.^parameterize to the plain Hash';
is Hash[Hash[Int,Str,Any],Int].^name, 'Hash[Hash[Int,Str,Any],Int]', 'nested';

my $h = Hash[Int,Str,Any].new;
is-deeply $h<a>, Any, 'a missing key';
is-deeply $h.default, Any, '.default';
is-deeply $h.of, Int, '.of';
is-deeply $h.keyof, Str, '.keyof';
is $h.^name, 'Hash[Int,Str,Any]', 'the name of the object';
is $h.new.^name, 'Hash[Int,Str,Any]', '.new of the object';
$h<a>++;
is $h<a>, 1, 'a key made by an operator';
throws-like { $h<b> = Nil }, X::TypeCheck::Assignment, 'Nil resets to the default, which is no Int';
throws-like { $h<b> = 'x' }, X::TypeCheck::Assignment, 'a value of another type';
is-deeply $h.clone<z>, Any, 'a clone';

my $p = Hash[Int,Str(),Any].new;
$p{1} = 2;
is-deeply $p.keys.list, ('1',), 'a plain hash with a default has Str keys';
is-deeply $p<z>, Any, 'and answers it';

nok Hash[Int,Str,Any] ~~ Hash[Int,Str], 'another type than the one without';
nok Hash[Int,Str] ~~ Hash[Int,Str,Any], 'nor the other way round';
nok Hash[Int,Str,Any].new ~~ Hash[Int,Str], 'an object';
ok Hash[Int,Str,Any].new ~~ Hash[Int,Str,Any], 'of its own type';
ok Hash[Int,Str,Any].new ~~ Associative[Int], 'it does Associative of its value type';
ok :{} ~~ Hash[Mu,Mu,Any], ':{ } is a Hash[Mu,Mu,Any]';
throws-like { my Hash[Int,Str] $x = Hash[Int,Str,Any].new }, X::TypeCheck::Assignment,
    'a variable of the type without';

my %d is Hash[Int,Str,Any];
is-deeply %d<a>, Any, 'a variable declared with the type';
is %d.^name, 'Hash[Int,Str,Any]', 'its name';
class Sub is Hash[Int,Str,Any] { }
is-deeply Sub.new<a>, Any, 'a class that inherits from it';

sub named(Int %h) { %h.^name }
is named(Hash[Int,Str,Any].new), 'Hash[Int,Str,Any]', 'an `Int %h` parameter keeps the type';
is-deeply Hash[Int:D,Str,Int].new<a>, Int, 'the default beside a definite value type';
ok Hash[Int,Str,Any] ~~ Associative[Int,Str], 'the type does Associative of its value and key types';
is Hash[Int,Str,Any].^roles.map(*.^name).join(' '),
    'Hash::Object[Int,Str,Any] Associative[Int] Associative[Int,Str] Associative Iterable', '.^roles';
my Int %k{Str};
is %k.^roles.map(*.^name).join(' '),
    'Hash::Object[Int,Str,Int] Associative[Int] Associative[Int,Str] Associative Iterable',
    '.^roles of a typed variable';
is Array[Int].^roles(:local).map(*.^name).join(' '), 'Array::Typed[Int] Positional[Int]',
    '.^roles(:local)';

# The keys the constructor is given are bound to the key type.
throws-like { Hash[Int,Int].new('a' => 1) }, X::TypeCheck::Binding, 'a key of another type';
throws-like { Hash[Int,Str].new(1, 1) }, X::TypeCheck::Binding, 'in a flat list';
is-deeply Hash[Int,Int()].new('5' => 1).keys.list, (5,), 'a coercion key type converts';
is Hash[Int,Mu].new('a' => 1, 1 => 2, '1' => 3).elems, 3, 'keys of one text are apart';
is Hash[Int,Str].new('a' => 1, 'b' => 2)<b>, 2, 'keys that fit';
