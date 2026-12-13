use Test;

# A native attribute holds no type object: storing one (or Nil) through the
# public rw accessor dies with the unbox refusal, as the same store to `$!x`
# or to a `my int32` variable does. Trait::Enum relies on this to reject a
# bad enum name (`self.x = Enum::{'bad'}`, which is Any) (#21753).

class Plain {
    has int32 $.i is rw;
    has num   $.n is rw;
}

class Struct is repr('CStruct') {
    has int32 $.i is rw;
    has num64 $.n is rw;
}

my $p = Plain.new(i => 1);
throws-like { $p.i = Any }, X::AdHoc,
    message => 'Cannot unbox a type object (Any) to int.',
    'Any into a native int attribute dies';
throws-like { $p.i = Nil }, X::AdHoc,
    message => 'Cannot unbox a type object (Nil) to int.',
    'Nil into a native int attribute dies';
throws-like { $p.n = Num }, X::AdHoc,
    message => 'Cannot unbox a type object (Num) to a num.',
    'Num into a native num attribute dies';
is $p.i, 1, 'the refused store leaves the attribute alone';

my $s = Struct.new(i => 1);
throws-like { $s.i = Any }, X::AdHoc,
    message => 'Cannot unbox a type object (Any) to int.',
    'Any into a CStruct int field dies';
throws-like { $s.n = Num }, X::AdHoc,
    message => 'Cannot unbox a type object (Num) to a num.',
    'Num into a CStruct num field dies';
is $s.i, 1, 'the refused store leaves the field alone';

$s.i = 7;
is $s.i, 7, 'a defined value still stores';

done-testing;
