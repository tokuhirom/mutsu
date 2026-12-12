use Test;

# The key coercions a subscript runs on its own run through the compiled
# method resolver (#20195): a user object's `.Str` keying a Str-keyed hash
# (inherited, multi, from a role) and a parameterized QuantHash's coercion
# type applied to the key.

plan 7;

class B { method Str { "k" } }
class C is B { }
my %h = k => 7;
is %h{C.new}, 7, 'an inherited Str keys the read';

class M {
    multi method Str(M:D:) { "m" }
    multi method Str(M:U:) { "type" }
}
my %g;
%g{M.new} = 1;
is %g.keys.join, 'm', 'a multi Str keys the store';

role Named { method Str { "r" } }
class R does Named { }
my %r = r => 'role';
is %r{R.new}, 'role', 'a role Str keys the read';
is (%r{R.new}:delete), 'role', 'and the delete';

my %qh := SetHash[Int()].new;
%qh{"42"} = 1;
is-deeply %qh.keys.List, (42,), 'a SetHash[Int()] coerces the stored key';
ok %qh{"42"}, 'and the looked-up key';
throws-like { %qh{"a"} }, X::Str::Numeric, 'a bad key throws the coercion failure';
