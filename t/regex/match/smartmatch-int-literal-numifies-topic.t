use Test;

# A number on the right of a smartmatch answers False for a topic it cannot
# read as a number, whether it is written as a literal or held in a variable
# (#23295). Only a topic that is not an `Any` has no candidate to answer it.

plan 24;

my $block = {...};
sub foo { }
class Plain { }
class Numy { method Numeric { 2 } }
class Err is Exception { }
class Bare is Mu { }

nok $block ~~ 2, 'a Block topic against an Int literal';
nok &foo ~~ 2, 'a Sub topic';
is (given $block { when 2 { 1 }; default { 3 } }), 3, '`when 2` with a Block topic';
nok Plain.new ~~ -2, 'a plain object against a negative literal';
nok (a => 1) ~~ 1, 'a Pair against an Int literal';
nok (a => 1) ~~ 2e0, 'a Pair against a Num literal';
ok (a => 1) !~~ 1, 'and negated';
is (given a => 1 { when 1 { 1 }; default { 3 } }), 3, '`when 1` with a Pair topic';
nok Err.new ~~ 2, 'a user exception';
nok Exception.new ~~ 2, 'an Exception';
my $failure = Failure.new("gone");
nok $failure ~~ 2, 'a Failure topic';
ok $failure.handled, 'which the match handles';

my $two = 2;
throws-like { Mu.new ~~ 0 }, X::Multi::NoMatch,
    message => /'infix:<===>(Int:D, Mu:D)'/, 'a Mu instance';
throws-like { Bare.new ~~ $two }, X::Multi::NoMatch,
    message => /'infix:<===>(Int:D, Bare:D)'/, 'a Mu descendant against a variable';
throws-like { given Bare.new { when 2.5 { 1 } } }, X::Multi::NoMatch,
    message => /'infix:<===>(Rat:D, Bare:D)'/, 'a Mu descendant and `when`';
nok Bare ~~ 2, 'its type object is just False';

nok $block ~~ $two, 'against a variable it is just False';
nok $block ~~ 2.5, 'a Rat literal answers False';
nok $block ~~ Inf, '`Inf` answers False';
ok Numy.new ~~ 2, 'an object with its own Numeric compares by it';
ok "2" ~~ 2, 'a Str topic numifies as before';
nok "abc" ~~ 2, 'an unnumifiable Str is False';
nok Any ~~ 2, 'a type object is False';
nok X::AdHoc.new ~~ 2, 'a built-in X:: exception keeps its own coercion';
