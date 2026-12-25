use Test;

# The message of `die` and `fail` with a type object or Nil (#23758).

plan 26;

sub thrown(&code) { quietly { try code(); $!.message } }

is thrown({ die Any }), '', 'die Any';
is thrown({ die Int }), '', 'die Int';
is thrown({ die Nil }), '', 'die Nil';
is thrown({ my $x; die $x }), '', 'die with an undefined variable';
is thrown({ die () }), '', 'die with an empty list';
is thrown({ die 1, Int }), '1', 'die 1, Int';
is thrown({ my class F { method Str { 'text' } }; die F }), 'text', 'a class with its own Str';
is thrown({ die Exception }), 'Died with undefined Exception', 'die Exception';
is thrown({ die X::AdHoc }), 'Died with undefined X::AdHoc', 'die X::AdHoc';
quietly {
    try { die Any };  is $!.payload.raku, 'Any', 'the payload stays Any';
    try { die Nil };  ok $!.payload === Nil, 'the payload stays Nil';
    try { die Any };  is $!.^name, 'X::AdHoc', 'the exception is X::AdHoc';
}

is thrown({ $! = Nil; die }), 'Died', 'a bare die';
is thrown({ $! = Nil; die() }), 'Died', 'die()';
is thrown({ try die 'first'; die }), 'first', 'a bare die throws $! again';
is thrown({ try die 'first'; die Nil }), '', 'die Nil does not';

sub failed($how) {
    given $how {
        when 'type' { fail Int }
        when 'nil'  { fail Nil }
        when 'none' { fail }
        when 'call' { fail() }
    }
}
quietly is failed('type').exception.message, '', 'fail Int';
quietly is failed('nil').exception.message, '', 'fail Nil';
is failed('none').exception.message, 'Failed', 'a bare fail';
is failed('call').exception.message, 'Failed', 'fail()';

# An exception without a message
is Exception.new.gist, 'Unthrown Exception with no message', 'not thrown';
try { die Exception.new }
is $!.gist.lines[0], 'Died with Exception', 'thrown';

# A topic outside Any against a range
throws-like { Mu ~~ (1..3) }, X::Range::Incomparable, what-endpoint => 'minimum', endpoint => 1;
throws-like { Mu.new ~~ ('a'..'c') }, X::Range::Incomparable,
    message => "Value of type 'Mu' cannot be compared with range minimum of type 'Str'";

# A method that neither the container nor its value has
my $x = 1;
throws-like { $x.VAR.nam }, X::Method::NotFound,
    message => /"of type 'Scalar'. You actually called" \s "'nam' on a container"/;
throws-like { $x.VAR.zork }, X::Method::NotFound, message => /"Possible causes" \s "are:"/;
