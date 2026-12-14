use Test;
use MONKEY-SEE-NO-EVAL;

# A chunk that declares many routines finds the one a call, a `&name` read or
# a lexical-sub capture names through its per-chunk name index (#9170); the
# answers are those of the plain walk.

plan 8;

my $src = (^300).map({ "sub rs$_ \{ $_ \}" }).join("\n") ~ q:to/END/;

    sub uses-test { use Test; 7 }
    multi sub fam(Int $x) { "int $x" }
    multi sub fam(Str $x) { "str $x" }
    sub outer-with-lexical {
        my sub inner($n) { $n * 2 }
        my &r = &inner;
        r(21)
    }
    my $acc = 0;
    $acc += uses-test() for ^3;
    my @out = $acc, rs0(), rs299(), fam(1), fam("a"), &fam.candidates.elems,
              outer-with-lexical(), (^300).map({ ::("&rs$_")() }).sum;
    @out
    END

my @r = EVAL $src;
is @r[0], 21, 'a sub holding a use runs on every call';
is @r[1], 0, 'the first of many declared subs';
is @r[2], 299, 'the last of many declared subs';
is @r[3], 'int 1', 'a multi family dispatches on Int';
is @r[4], 'str a', 'and on Str';
is @r[5], 2, '&fam names the whole family';
is @r[6], 42, 'a my sub read as &inner inside a routine';
is @r[7], (^300).sum, 'every declared sub is reachable by name';
