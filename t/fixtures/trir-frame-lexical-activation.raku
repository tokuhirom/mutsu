# Fixture for t/vm/scope/adr20992-trir-frame-lexical-activation.t: TRIR
# frame-lexical siblings (`wrap` calls `leaf` by bare name, per element) whose
# free variables are their declaring activation's, with a second activation of
# the same declaring routine started from inside the first one (`render`
# reached again through a callback) and a third one after both return.
use nqp;

sub render(\items, str $tag) {
    my str @out;
    my str $sep = '|';
    sub leaf(\v --> Nil) {
        my str $s = v.Str;
        nqp::push_s(@out, $tag);
        nqp::push_s(@out, $sep);
        nqp::push_s(@out, $s);
        nqp::push_s(@out, $sep);
    }
    sub wrap(\list --> Nil) {
        for list.list {
            leaf($_);
            nqp::push_s(@out, ';');
        }
    }
    wrap(items);
    nqp::join('', @out)
}

class Nested {
    has $.depth;
    method Str() { render([1, 2], "inner{$.depth}") }
}

say render([1, 2, 3], 'a');
say render([Nested.new(depth => 1), 'x', Nested.new(depth => 2)], 'outer');
say render(['y'], 'b');
