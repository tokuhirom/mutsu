use Test;

# A subclass's plain method overrides a parent's `proto method` that has its
# own body. From DNS::Zone: `ResourceRecordData` declares
# `proto method type() {}` and each record class defines `method type()`.

plan 6;

class P { proto method type() {} }
class A is P { method type() { 'A' } }
is A.new.type, 'A', 'a subclass method overrides a parent proto with an empty body';
is A.type, 'A', 'also on the type object';
is-deeply P.new.type, Nil, 'the parent still runs its own proto body';

class Q { proto method t() { 'proto' } }
class B is Q { }
is B.new.t, 'proto', 'a subclass without the method inherits the proto';

class R { proto method u(|) {*}; multi method u(Int) { 'int' } }
class C is R { multi method u(Str) { 'str' } }
is C.new.u('x'), 'str', 'a subclass multi still dispatches under the inherited proto';
is C.new.u(1), 'int', 'and finds the parent candidate';
