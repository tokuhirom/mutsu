use Test;

# A role's stub `method m(|) { ... }` is satisfied by a `proto method m`
# a parent class declares, even when every candidate of that proto is a
# `m:sym<...>` method (CSS::Module's `Gen::External` roles, #21423). The
# composed stub must not count as a nearer `only` method hiding the proto.

plan 5;

role R { method string (|) { ... } }

class A {
    proto method string(|) {*}
    multi method string(Int $x) { "int:$x" }
    method string:sym<a>($x) { "sym:$x" }
}

lives-ok { EVAL 'class B is A does R { }' },
  'a role stub is satisfied by an inherited proto (is ... does)';
lives-ok { EVAL 'class C { also is A; also does R; }' },
  'a role stub is satisfied by an inherited proto (also is / also does)';

class D is A does R { }
is D.new.string(3), 'int:3', 'the call reaches the inherited proto';

class P { proto method only-proto(|) {*} }
role RP { method only-proto(|) { ... } }
lives-ok { EVAL 'class E is P does RP { }' },
  'a bare inherited proto satisfies the stub';

# A nearer plain method still overrides an inherited proto.
class F is A { method string($x) { "plain:$x" } }
is F.new.string(4), 'plain:4', 'a nearer plain method still overrides the proto';
