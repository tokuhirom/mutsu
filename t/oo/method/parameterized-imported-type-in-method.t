use Test;
use NativeCall;

# `Pointer[uint8]` names the same type in a method as in a sub (#23363).
plan 2;

class A {
    method t { Pointer[uint8] }
    method b { -> { Pointer[uint8] }.() }
}
sub t { Pointer[uint8] }
is A.t.^name, t.^name, 'in a method';
is A.b.^name, t.^name, 'in a block of a method';
