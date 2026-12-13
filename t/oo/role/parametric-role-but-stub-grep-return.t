use Test;

# A parametric role mixed into a value with `but` checks its stubbed methods
# against the value, not against the role's pun class (Test::Fuzz's
# `&f but Fuzzed[...]`), and a `return` in a `sub` passed to `.grep` ends
# that call, not the enclosing routine.

plan 6;

sub foo($x) { }

{
    role P[:$r] { method signature {...}; method rr { $r } }
    my &u = &foo but P[:r(Int)];
    is &u.rr, Int, 'a parametric role with a stub mixes into a Sub that has the method';
    is &u.signature.raku, ':($x)', 'the Sub keeps its own signature';
}

{
    role Q[$n] { method chars {...}; method n { $n } }
    my $s = "abc" but Q[7];
    is $s.n, 7, 'a positional parametric role mixes into a Str';
    is $s.chars, 3, 'the stub is satisfied by Str.chars';
}

{
    sub o() {
        my @r = (1, Int).grep(sub ($x) { return False if $x; return True });
        "got {@r.raku}"
    }
    is o(), 'got [Int]', 'return False in a grep sub ends the callback';
}

{
    sub p() {
        my @r = (1, 2, 3).grep(sub ($x) { return $x %% 2; CATCH { return False } });
        @r.elems
    }
    is p(), 1, 'return with a CATCH block in a grep sub';
}
