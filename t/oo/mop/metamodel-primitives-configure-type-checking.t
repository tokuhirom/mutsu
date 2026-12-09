use Test;

plan 7;

# `Metamodel::Primitives.configure_type_checking` on a class declared with
# `class`. It used to accept only a `create_type` type ("first argument must
# be a custom type"), so JSONHound's `Either` failed in its BEGIN.

# :call_accepts -- a nominal check against the class asks its HOW's
# accepts_type, here any defined value.
class Either {
    has @.either-types;
    method ACCEPTS($topic) { $topic ~~ any(@!either-types) }
    method ^parameterize($, *@either-types) { Either.new(:@either-types) }
    method ^accepts_type(|c) { c[1].DEFINITE }
}
BEGIN Metamodel::Primitives.configure_type_checking(Either, (Either, Any, Mu), :call_accepts);

my Either $v = 5;
is $v, 5, 'a typed variable takes what accepts_type allows';
dies-ok { my Either $w = Int; $w = Str }, 'and rejects what it refuses';

my $e = Either[Int, Str];
ok 42 ~~ $e, 'the parameterized instance still smartmatches through ACCEPTS';
nok 4.2 ~~ $e, '... and rejects';

# :authoritative cache -- an instance is exactly the listed types.
class Plain { }
BEGIN Metamodel::Primitives.configure_type_checking(Plain, (Plain, Int, Any, Mu), :authoritative);
ok Plain.new ~~ Int, 'an instance is a type listed in the cache';
ok Plain.new ~~ Plain, 'and its own type';
nok 3 ~~ Plain, 'a value of a listed type is not the class';
