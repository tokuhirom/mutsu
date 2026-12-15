use Test;

# A routine of a package or class body that rebinds one of the body's own
# lexicals to an immutable value (`our sub f { $r := 7 }`) leaves that
# lexical readonly for the body's later statements too, also when a `BEGIN`
# split the body and its slot for the name went stale (#22353).

plan 7;

package R {
    my $r = 1;
    BEGIN { 1 }
    our sub f { $r := 7 }
    f();
    try { $r = 2 };
    our $err = $!;
    our $val = $r;
}
isa-ok $R::err, Exception, 'a BEGIN-split body refuses the assignment';
is $R::err.message, 'Cannot assign to an immutable value', 'with the immutable message';
is $R::val, 7, 'the rebound value stays';

package R2 {
    my $r = 1;
    our sub f { $r := 7 }
    f();
    try { $r = 2 };
    our $err = $!;
}
isa-ok $R2::err, Exception, 'a body without a BEGIN refuses it too';

class K {
    my $k = 1;
    BEGIN { 1 }
    method rb { $k := 8 }
    method get { $k }
    method set { $k = 3 }
}
K.rb;
throws-like { K.set }, Exception, 'a method assigning after another rebound it';
is K.get, 8, 'the class-body lexical keeps the rebound value';

class K2 {
    my $k = 1;
    method set { $k = 3 }
    method get { $k }
}
K2.set;
is K2.get, 3, 'a writable class-body lexical still takes the assignment';
