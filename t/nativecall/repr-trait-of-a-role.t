use v6;
use Test;

# The class a role puns to has the representation the role declares; the role
# itself cannot be instantiated.

plan 6;

role Plain is repr('CStruct') { has int32 $.x }
role Typed[::T] is repr('CStruct') { has int32 $.x }
role User[::T] does Typed[T] { }
role Default { }

is Plain.REPR, 'Uninstantiable', 'a role';
is Plain.^pun.REPR, 'CStruct', 'its pun';
is Typed[Int].REPR, 'Uninstantiable', 'a parameterized role';
is Typed[Int].^pun.REPR, 'CStruct', 'its pun';
is User[Int].^roles(:!transitive)[0].^pun.REPR, 'CStruct', 'the pun of a composed role';
is Default.^pun.REPR, 'P6opaque', 'the pun of a role without the trait';
