use v6;
use Test;

# `when Inf` smartmatches the topic against the number Inf; only `when *`
# matches everything. `given 25.0 { when Inf { ... } }` took the branch,
# so Avro's IEEE encoder returned the bit pattern of infinity for every
# finite number. Identical under raku.

plan 9;

sub classify($x) {
    given $x {
        when NaN  { "nan" }
        when Inf  { "inf" }
        when -Inf { "-inf" }
        when 0    { "zero" }
        default   { "finite" }
    }
}

is classify(25.0), "finite", "a Rat is not Inf";
is classify(2.5e0), "finite", "a finite Num is not Inf";
is classify(7), "finite", "an Int is not Inf";
is classify(Inf), "inf", "Inf matches when Inf";
is classify(-Inf), "-inf", "-Inf matches when -Inf";
is classify(0), "zero", "zero";
is classify(1e300 * 1e300), "inf", "a computed infinity matches";

my $r = do given 3 { when * { "whatever" } };
is $r, "whatever", "when * still matches everything";
is (do given "x" { when Inf { "inf" }; default { "other" } }), "other",
    "a Str topic does not match when Inf";
