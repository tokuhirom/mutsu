use Test;

# rakudo 2026.11 is the reference (#23143).

plan 8;

# --- classify / categorize with nothing to classify with
for <classify categorize> -> $name {
    throws-like { "abc"."$name"() }, X::AdHoc, message => /"Must specify something to $name with, a Callable, Hash or List"/,
        "a string's .$name";
    throws-like { (1, 2)."$name"() }, X::AdHoc, "a list's .$name";
    throws-like { []."$name"() }, X::AdHoc, "an empty array's .$name";
    is-deeply (1, 2)."$name"({ $_ %% 2 ?? 'e' !! 'o' })<e>, $[2], ".$name with a block";
}
