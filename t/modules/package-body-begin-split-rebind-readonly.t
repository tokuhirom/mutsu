use Test;

# A package or class body holding a `BEGIN` runs its later statements as a
# split run-time part, which binds the body's own lexicals through the package
# store. A `:=` of an immutable value there seated a readonly binding cell and
# then recorded it as decided writable, so a later assignment went through
# (#22110).

plan 8;

package P {
    my $p = 1;
    BEGIN { 1 }
    $p := 7;
    try { $p = 2 };
    our $err = $!;
    our $val = $p;
}
isa-ok $P::err, Exception, 'a package body refuses an assignment after := 7';
is $P::err.message, 'Cannot assign to an immutable value', 'with the immutable message';
is $P::val, 7, 'the bound value stays';

class C {
    my $c = 1;
    BEGIN { 1 }
    $c := 7;
    try { $c = 2 };
    our $err = $!;
    our $val = $c;
}
isa-ok $C::err, Exception, 'a class body refuses it too';
is $C::val, 7, 'the class body value stays';

package T {
    my $t = 1;
    BEGIN { 1 }
    my $o = 5;
    $t := $o;
    $t = 9;
    our $val = $o;
}
is $T::val, 9, 'a := to another variable stays writable through it';

package U {
    my $u = 1;
    BEGIN { 1 }
    $u = 3;
    our sub h { $u }
}
is U::h(), 3, 'a plain assignment in the split body still lands';

package S {
    my $s = 1;
    BEGIN { 1 }
    $s := 7;
    our sub g { $s }
}
is S::g(), 7, 'a routine of the body reads the new binding';
