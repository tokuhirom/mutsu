use Test;

# The default of an omitted parameter that is one bare word (an enum value, a
# type name, a constant) keeps meaning what it means where the signature is
# written, call after call.

plan 34;

enum Mode <slow fast>;
class K { method who() { 'outer K' } }
constant LIMIT = 42;
my $calls = 0;
sub counted() { ++$calls }

sub named-enum(Mode :$m = slow) { $m }
sub pos-enum($a, Mode $m = fast) { $m }
sub plain-enum(:$m = fast) { $m }
sub type-object(:$k = K) { $k }
sub typed-object(K :$k = K) { $k }
sub constant-word(:$n = LIMIT) { $n }
sub called(:$n = counted) { $n }
sub qualified(:$m = Mode::fast) { $m }
sub copied(:$m is copy = slow) { my $was = $m; $m = 'changed'; $was }

class C {
    method named-enum(Mode :$m = slow) { $m }
    method plain-enum(:$m = fast) { $m }
    method type-object(:$k = K) { $k }
    method typed-object(K :$k = K) { $k }
    method constant-word(:$n = LIMIT) { $n }
    method called(:$n = counted) { $n }
    method copied(Mode :$m is copy = slow) { my $was = $m; $m = fast; $was }
}
my $c = C.new;

for 1..3 -> $round {
    is-deeply (named-enum(), pos-enum(1), plain-enum(), qualified()),
        (slow, fast, fast, fast), "enum values, subs, round $round";
    is (type-object(), typed-object()).map(*.who), 'outer K outer K',
        "type objects, subs, round $round";
    is-deeply ($c.named-enum, $c.plain-enum), (slow, fast),
        "enum values, methods, round $round";
    is ($c.type-object, $c.typed-object).map(*.who), 'outer K outer K',
        "type objects, methods, round $round";
    is-deeply (constant-word(), $c.constant-word), (42, 42), "constants, round $round";
    is-deeply (copied(), $c.copied), (slow, slow), "is copy, round $round";
}

is (called(), called(), $c.called, $c.called), '1 2 3 4', 'a word that calls a routine calls it each time';

# A caller's own types and variables of the same names are not the signature's.
{
    my class K { method who() { 'inner K' } }
    my enum Other <quick slower>;
    for 1..2 {
        is type-object().who, 'outer K', 'a caller\'s type of the name, sub';
        is $c.typed-object.who, 'outer K', 'a caller\'s type of the name, method';
    }
    sub inner(:$k = K, :$m = slower) { $k.who ~ $m.^name }
    is inner() ~ inner(), 'inner KOtherinner KOther', 'an inner signature means the inner names';
}

# A role's type parameter is another type in each class.
role R[::T] { method made(:$t = T) { $t.^name } }
class RI does R[Int] { }
class RS does R[Str] { }
is (RI.made, RS.made, RI.made, RS.made), 'Int Str Int Str', 'a type parameter as a default';

# The check of a default still holds, and a wrong one fails each time.
sub looks(--> Mu) { 'no mode' }
sub wrong(Mode :$m = looks) { $m }
for 1..2 {
    throws-like { wrong() }, X::TypeCheck::Binding::Parameter, 'a default of a wrong type, sub';
}
class W { method m(Mode :$m = looks) { $m } }
throws-like { W.m }, X::TypeCheck::Binding::Parameter, 'a default of a wrong type, method';
throws-like { W.new.m }, X::TypeCheck::Binding::Parameter, 'a default of a wrong type, again';

# Declared later at run time.
my &late = EVAL 'my enum Late <aa bb>; sub (:$m = bb) { $m.Int }';
is late() + late(), 2, 'names of an EVAL';

# A `my enum`, beside a caller's own enum with a key of the same name.
{
    my enum Inner <red blue>;
    sub of-inner(Inner :$i = blue) { $i }
    sub of-inner-pos(Inner $i = red) { $i }
    sub calling() { my enum Inner <blue red>; (of-inner(), of-inner-pos()) }
    for 1..2 {
        is-deeply (of-inner(), of-inner-pos()), (blue, red), 'the keys of a `my enum`';
        is-deeply calling(), (blue, red), 'called where another enum has the keys';
    }
}
