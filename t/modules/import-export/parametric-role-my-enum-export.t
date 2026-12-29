use Test;
use lib 't/lib';
use TaggedPacking :Order;

plan 2;
class Packet does TaggedPacking[Backward] { }
is Packet.new.order, Backward, 'a role parameter keeps its declaring enum across use';
throws-like { EVAL 'class Wrong does TaggedPacking[1] { }' },
    X::Role::Parametric::NoSuchCandidate, 'the underlying integer is not an enum member';
