use Test;

# The roles of the caller stay known as such while an EVAL runs, and those of
# the EVAL end up where rakudo leaves them (#25382).

plan 7;

role Caller-Role { method hi { "hi" } }

is GLOBAL::.keys.grep("Caller-Role").elems, 1, "a role is in GLOBAL";
is EVAL(q[GLOBAL::.keys.grep("Caller-Role").elems]), 1, "... and still is for code in an EVAL";
is EVAL(q[role Own-Role { method yo { "yo" } }; (class { also does Own-Role; also does Caller-Role }).new.yo]),
    "yo", "a class composes a role of the EVAL beside one of the caller";
is EVAL(q[(class { also does Caller-Role; has $.a }).new(a => 3).a]), 3,
    "a class of the EVAL with a role of the caller is constructed";
is GLOBAL::.keys.grep("Own-Role" | "Caller-Role").sort.join(" "), "Caller-Role Own-Role",
    "both roles are in GLOBAL afterwards";
is (class :: does Caller-Role { }).new.hi, "hi", "the role of the caller works as before";
my $given = EVAL q[role Given-Back { method z { 26 } }; Given-Back];
is $given.new.z, 26, "a role that the EVAL returns is usable";
