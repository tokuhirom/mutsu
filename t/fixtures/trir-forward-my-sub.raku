# Driver for t/vm/codegen/adr19656-trir-forward-my-sub-link.t (ADR-19656).
# Every call below is from a TRIR routine to a `my sub` declared AFTER it in
# the same scope. The scope's exit proves which routine the name denotes, and
# the site's first call links it for good. Each shape is called several times:
# the first call links, the later ones run through the link.
use nqp;

# Mutual recursion inside a `module` block, as JSON::Fast's parse-obj and
# parse-thing are: one direction is necessarily a forward reference.
module Fwd {
    our sub depth(str $text) {
        my int $pos = 0;
        my $d = walk($text, $pos);
        "$d pos=$pos"
    }
    my sub walk(str $text, int $pos is rw) {
        my int $best = 0;
        while nqp::islt_i($pos, nqp::chars($text)) {
            my int $c = nqp::ordat($text, $pos);
            $pos = nqp::add_i($pos, 1);
            if nqp::iseq_i($c, 40) {
                my int $inner = nest($text, $pos);
                $best = $inner if nqp::isgt_i($inner, $best);
            }
            elsif nqp::iseq_i($c, 41) {
                return $best;
            }
        }
        $best
    }
    my sub nest(str $text, int $pos is rw) { nqp::add_i(walk($text, $pos), 1) }
}

say "depth => ", Fwd::depth($_) for '(()(()))', '()', '((((x))))', '(()(()))';

# The forward name is the block's own routine, not a same-named `my sub` of a
# nested block, which the caller cannot see.
module Shadow {
    our sub call-it(int $n) { pick-one($n) }
    {
        my sub pick-one(int $n) { nqp::mul_i($n, 1000) }
        say "inner pick-one => ", pick-one(2);
    }
    my sub pick-one(int $n) { nqp::add_i($n, 1) }
}
say "shadow => ", (Shadow::call-it(1), Shadow::call-it(2), Shadow::call-it(3)).join(",");

# At unit scope too, with a native `is rw` argument: the write must land.
sub bump-twice(int $p is rw) { late-bump($p); late-bump($p); $p }
sub late-bump(int $p is rw) { $p = nqp::add_i($p, 1); $p }
for ^3 {
    my int $p = 10;
    say "bump-twice => ", bump-twice($p), " p=", $p;
}

# A type-checked parameter still checks every call through the link: a value
# it refuses takes the generic path and raises what the untyped call raises.
sub count-codes($x) { late-count($x) }
sub late-count(Uni:D \codes) { codes.elems }
say "count-codes => ", (count-codes("abc".NFD), count-codes("de".NFD)).join(",");
say "count-codes Str => ", (try count-codes("abc")) // "died: {$!.^name}";
say "count-codes again => ", count-codes("xyz".NFD);

# A wrapper installed AFTER the site has linked must still be reached.
sub call-late(int $n) { late-target($n) }
sub late-target(int $n) { nqp::add_i($n, 1) }
say "before wrap => ", (call-late(1), call-late(2), call-late(3)).join(",");
&late-target.wrap(-> $n { callsame() * 100 });
say "after wrap => ", (call-late(1), call-late(2)).join(",");

# A `multi` is a dispatcher, not one body: its forward calls stay generic.
sub call-multi($x) { late-multi($x) }
multi sub late-multi(Int $x) { "Int $x" }
multi sub late-multi(Str $x) { "Str $x" }
say "multi => ", (call-multi(1), call-multi("a"), call-multi(2)).join(",");
