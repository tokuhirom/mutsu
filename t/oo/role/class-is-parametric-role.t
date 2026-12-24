use Test;

# `is` on a role inherits the role's pun, a parametric role's included, so the
# class may have a method beside the role's multi (#23425).
plan 7;

role Moo[$n = 1] { multi method moo(*%_) { $n } }
class Cow is Moo { method moo(|c) { 'cow' } }
is Cow.new.moo, 'cow', 'the class method hides the inherited multi';

class Bull is Moo[4] { method moo(|c) { 'bull ' ~ callsame() } }
is Bull.new.moo, 'bull 4', 'callsame reaches the role with its argument';

class Calf is Moo { }
is Calf.new.moo, 1, 'the default argument of the role';
ok Calf ~~ Moo, 'the class does the role';

role Plain { multi method baa(*%_) { 'plain' } }
class Sheep is Plain { method baa(|c) { 'sheep ' ~ callsame() } }
is Sheep.new.baa, 'sheep plain', 'a role without parameters';
is Sheep.^parents(:local).elems, 1, 'the pun is a parent';
is Cow.^parents(:local).elems, 1, 'and so is the parametric one';
