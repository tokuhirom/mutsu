use Test;

# `Mu.does` with a value argument asks about the value's type; a string never
# names a role, and an enum value mixed in with `but` does not make the
# receiver do the enum's type (#20631). Expected answers are rakudo 2026.11's.

plan 16;

role R { }
enum Color <Red Green>;

nok (42 but R).does("R"), 'a role name as a string is a Str, not the role';
nok (7 but Red).does(Red), 'a mixed-in enum value does not do its own value';
nok (7 but Red).does(Color), 'a mixed-in enum value does not do the enum type';
nok (7 but Green).does(Red), 'a different mixed-in enum value';
nok 42.does("Int"), 'a type name as a string is a Str';
ok "x".does("y"), 'a Str does any string argument (Str)';
ok "x".does(Str), 'a Str does Str';
ok ("a" but R).does("b"), 'a Str mixin does a string argument';
ok (42 but R).does(42), 'an Int argument stands for Int';
ok (42 but R).does(Int), 'a mixin does its inner type';
ok (42 but R).does(R), 'a mixin does its mixed-in role';
nok (42 but R).does(Str), 'a mixin does not do an unrelated type';
ok Red.does(Red), 'an enum value does its own value (its type)';
ok Red.does(Color), 'an enum value does its enum type';
ok Red.does(Green), 'an enum value does another value of its enum';
is (7 but Red).Color, Red, 'the mixed-in enum value is still reachable';
