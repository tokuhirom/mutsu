use nqp;

# Fixture for t/vm/codegen/adr20992-trir-sigilless-local.t: a TRIR routine
# binds a sigilless local (`my \x := EXPR`) and reads it as a `for` source,
# an `nqp::` operand, a method receiver and a call argument. The binding is
# exactly the bound value: a list stays a list, and an itemized value bound
# from a container is iterated once. Every routine is called at least twice.

sub keys-of(\h --> Str) {
    my str @out;
    my \pairs := h.list;
    for pairs {
        nqp::push_s(@out, .key.Str);
    }
    nqp::push_s(@out, pairs.Str.chars.Str);
    nqp::join(',', @out)
}

sub tag(\x --> Str) { nqp::istype(x, Positional) ?? "P" !! "S" }

sub pass-on(\v --> Str) {
    my \w := v.Str;
    tag(w) ~ w.chars
}

# A sigilless local bound to an element's container: `for` over it sees the
# item, one iteration, as on the untyped path.
sub once(\list --> Int) {
    my int $n = 0;
    my \first := list.value;
    for first {
        $n = $n + 1;
    }
    $n
}

for ^2 {
    say "keys => ", keys-of((a => 1, b => 2, c => 3));
    say "pass => ", pass-on(12345);
    say "once => ", once((x => [1, 2, 3])), " ", once((x => $[1, 2, 3]));
}
