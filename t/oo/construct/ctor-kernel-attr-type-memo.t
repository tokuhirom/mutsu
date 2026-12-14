use Test;

# The construction kernel reads a typed attribute's type-check memo key once
# per class shape; every construction must still accept and refuse exactly
# as a fresh check does.

plan 10;

class Node { }
class Leaf is Node { }
class Other { }

class Holder { has Node $.n }

is Holder.new(n => Node.new).n.^name, 'Node', 'a typed attribute accepts its type';
is Holder.new(n => Leaf.new).n.^name, 'Leaf', 'and a subclass, from the kernel';
throws-like { Holder.new(n => Other.new) }, X::TypeCheck::Assignment,
    'a refused value dies';
throws-like { Holder.new(n => Other.new) }, X::TypeCheck::Assignment,
    'and dies again';
is Holder.new(n => Node).n.^name, 'Node', 'a type object passes';
is Holder.new(n => Leaf.new).n.^name, 'Leaf', 'accepted again after a refusal';

# A subset attribute keeps its where check per value.
subset Small of Int where * < 10;
class S { has Small $.v }
is S.new(v => 3).v, 3, 'a subset attribute accepts a matching value';
throws-like { S.new(v => 30) }, X::TypeCheck::Assignment, 'and refuses one its where rejects';

# A role-typed attribute.
role R { }
class RD does R { }
class RH { has R $.r }
is RH.new(r => RD.new).r.^name, 'RD', 'a role-typed attribute accepts a doer';
throws-like { RH.new(r => Other.new) }, X::TypeCheck::Assignment,
    'and refuses a non-doer';
