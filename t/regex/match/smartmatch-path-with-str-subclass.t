use v6;
use Test;

# An object of a class derived from `Str` matches another object by that one's
# string, as the string itself does (#25263).

plan 9;

class S is Str { }
class Named { method Str { 'a' } }
my $s = S.new(value => 'a');

ok 'a'.IO ~~ $s, 'a path';
nok 'b'.IO ~~ $s, 'another path';
ok $s.ACCEPTS('a'.IO), 'ACCEPTS of a path';
ok 'a'.ACCEPTS('a'.IO), 'the plain string';
ok Named.new ~~ $s, 'an object with its own Str';
ok 'a' ~~ $s, 'a string';
nok Any ~~ $s, 'a type object';
nok <a b> ~~ $s, 'a list';
ok $s ~~ $s, 'itself';
