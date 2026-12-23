use Test;

plan 9;

# A `*%o` holds the arguments themselves: a `Nil` stays `Nil` (#23300).
sub read(*%o) { %o<u> }
ok read(u => Nil) =:= Nil, '%o<u> is Nil';
is read(u => 1), 1, 'any other argument is read as it is';
sub missing(*%o) { %o<zz>.^name }
is missing(u => Nil), 'Any', 'a missing key is Any';
sub slice(*%o) { %o<u v w>.raku }
is slice(u => Nil, v => 1), '(Nil, 1, Any)', 'a slice';
sub computed(*%o) { my $k = 'u'; %o{$k}.^name }
is computed(u => Nil), 'Nil', 'a computed key';
sub bound(*%o) { my %p := %o; %p<u>.^name }
is bound(u => Nil), 'Nil', 'through a bound hash';
sub implicit { %_<u>.^name }
is implicit(u => Nil), 'Nil', '%_';
class C { method m(*%o) { %o<u>.^name } }
is C.m(u => Nil), 'Nil', 'in a method';
sub copied(*%o) { my %h = %o; %h<u>.^name }
is copied(u => Nil), 'Any', 'a copy into a variable has containers, which refuse Nil';
