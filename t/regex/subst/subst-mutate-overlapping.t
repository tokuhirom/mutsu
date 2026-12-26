use v6;
use Test;

# `.subst-mutate` takes `:ov` and `:ex`, and `.subst` their long spellings:
# rakudo replaces each match in turn and goes on where the last one ended.

plan 11;

$_ = "aaa";
is .subst-mutate("aa", "q", :ov).join("|"), "aa|aa", "the matches of a string pattern";
is $_, "qaq", "... replaced in the variable";

$_ = "aaa";
.subst-mutate(/aa/, "q", :!ov);
is $_, "qa", ":!ov replaces the first match";

$_ = "abc";
nok .subst-mutate(/x/, "q", :ex), ":ex without a match";
is $_, "abc", "... leaves the variable";

$_ = "abcdef";
.subst-mutate(/(\w)\w/, { $0.uc }, :ov);
is $_, "AcdefBdefCefDfE", "a block sees each match";

my @a = "aaa";
@a[0].subst-mutate(/aa/, "q", :ov);
is @a[0], "qaq", "an array element is written";

is "abab".subst(/ab/, "q", :overlap), "qq", ".subst(:overlap)";
is "abab".subst(/ab/, "q", :exhaustive), "qq", ".subst(:exhaustive)";

$_ = "abcdef";
throws-like { .subst-mutate(/\w\w\w/, "-", :ov) }, Exception,
    message => "Substring length (-2) cannot be negative", "a longer overlap is refused";
is $_, "abcdef", "... and the variable is left";
