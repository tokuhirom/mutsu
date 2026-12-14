use Test;

plan 28;

# A candidate with a required named parameter the call does not pass never
# binds, so the stage program skips it instead of refusing the whole stage.
my class Marker is Int { }
multi sub pick-one(\h, $n, Marker :$pos!) { "pos" }
multi sub pick-one(\h, $n, :&cmp = &[cmp], :$force) { "plain" ~ ($force ?? "-force" !! "") }

my @k;
is pick-one(@k, 1), "plain", "required named absent: the other candidate wins";
is pick-one(@k, 1), "plain", "same answer on a repeated call";
is pick-one(@k, 1, :force), "plain-force", "an optional named argument";
is pick-one(@k, 1, :pos(Marker.new(3))), "pos", "the required named supplied";
dies-ok { pick-one(@k, 1, :pos("x")) }, "a wrong type for the required named dies";
is pick-one(@k, 2), "plain", "plain again after the other calls";

# An untyped @ / % parameter is decided by the argument's type.
multi sub shape(@a, $x) { "positional" }
multi sub shape(%h, $x) { "associative" }
multi sub shape($s, $x) { "scalar" }
my $item = [1, 2];
for ^2 {
    is shape([1, 2], 0), "positional", "an Array";
    is shape((1, 2), 0), "positional", "a List";
    is shape({ a => 1 }, 0), "associative", "a Hash";
    is shape(42, 0), "scalar", "an Int";
    is shape($item, 0), "positional", "an itemized Array";
    is shape((1, 2).map(* + 1), 0), "positional", "a Seq";
    is shape((a => 1), 0), "associative", "a positional Pair";
    is shape(Map.new((a => 1)), 0), "associative", "a Map";
    is shape(1..3, 0), "positional", "a Range";
    is shape("s", 0), "scalar", "a Str";
    is shape(Int, 0), "scalar", "a type object";
}
