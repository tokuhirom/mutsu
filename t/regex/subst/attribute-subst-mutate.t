use v6;
use Test;

# `subst-mutate` on a `$` attribute holding a Str writes the attribute
# (#20951).

plan 5;

{
    class S { has $!s = "abc"; method go { $!s.subst-mutate("b", "x"); $!s } }
    is S.new.go, 'axc', 'a private attribute is substituted in place';
}

{
    class S2 { has $!s; method go { $!s = "abc"; $!s.subst-mutate("b", "x"); $!s } }
    is S2.new.go, 'axc', 'after an assignment in the same method';
}

{
    class S3 {
        has $.s = "aaa";
        method go { $!s.subst-mutate("a", "b", :g); self }
    }
    is S3.new.go.s, 'bbb', 'the public accessor reads the substituted value, with :g';
}

{
    class S4 {
        has $!s = "abc";
        method go { $!s.subst-mutate("b", "x") }
        method get { $!s }
    }
    my $o = S4.new;
    my $m = $o.go;
    is ~$m, 'b', 'subst-mutate returns the match';
    is $o.get, 'axc', 'another method reads the substituted attribute';
}
