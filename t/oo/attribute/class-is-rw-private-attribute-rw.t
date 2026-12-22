use Test;

plan 6;

# `is rw` on a class or role marks every attribute rw, private ones too;
# only `is readonly` opts out (#22518).
class C is rw { has $!z; has $.p is readonly; has $.a; method setz { $!z = 3; $!z } }
is-deeply C.^attributes.map(*.rw).List, (True, False, True), 'class is rw: private attribute reports .rw';
is C.new.setz, 3, 'the private attribute is still writable from a method';
my $c = C.new(a => 1);
$c.a = 5;
is $c.a, 5, 'public accessor stays rw';
ok !C.^methods.map(*.name).grep('z'), 'no accessor for the private attribute';

role R is rw { has $!q; has $.r }
class D does R {}
is-deeply R.^attributes.map(*.rw).List, (True, True), 'role is rw: private attribute reports .rw';
is-deeply D.^attributes.map(*.rw).List, (True, True), 'composed class keeps it';
