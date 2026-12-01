# `.?name` on a type that lacks the method answers Nil, and the first such
# miss builds its suggestion table from the owners of the receiver's MRO
# only (#19821). The suggestions themselves still follow rakudo.
use Test;

plan 4;

is-deeply Any.?close, Nil, '.?close on Any is Nil';
is-deeply 42.?no-such-method, Nil, '.?no-such-method on an Int is Nil';
throws-like { 42.elemz }, X::Method::NotFound,
    message => /'elems'/, 'a plain miss still suggests a near name';
throws-like { Any.sya }, X::Method::NotFound, 'a miss on Any still throws';
