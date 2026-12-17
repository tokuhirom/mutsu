use Test;
use NativeCall;

# A `constant` type alias whose name starts with an underscore
# (`my constant __syscall_slong_t = int64`, MQ::Posix) is an alias like any
# other: a CStruct member typed with it is a native field starting at zero,
# not the alias's type object (#22447).

plan 4;

class Outer {
    my constant __slong = int64;
    my constant _num    = num64;
    class A is repr('CStruct') {
        has __slong $.i;
        has _num    $.n;
    }
    method a { A.new }
    method b { A.new(i => 7).i }
}

my $a = Outer.a;
is $a.i, 0, 'an int64 alias starts at 0';
is $a.n, 0e0, 'a num64 alias starts at 0e0';
is Outer.b, 7, 'the field takes a value';
is Outer::A.new.i, 0, 'also when built from outside the declaring class';
