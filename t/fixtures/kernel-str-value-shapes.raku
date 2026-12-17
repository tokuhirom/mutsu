# Loops over `Str` value slots (ADR-22513): `~`, `eq` / `ne`, `.chars` and
# inlined `Str` methods, each printed as `name=answer`. Run by
# t/control/loop-kernel-str-value-differential.t with kernels on, off and
# with the JIT off: the three transcripts must agree.

# `~` into a slot (a prepend, not an append-only slot), read back as the
# next iteration's operand.
{
    my $s = "a"; my int $i = 0;
    while $i < 2000 { $s = "b" ~ $s; $i = $i + 1 }
    say "grow=", $s.chars, ",", $s.substr(0, 4);
}

# `eq` / `ne` against a constant and between two slots, and `.chars`.
{
    my $a = "ab"; my $b = "abc"; my $n = 0; my int $i = 0;
    while $i < 3000 {
        $n++ if $a eq "ab";
        $n++ if $a ne $b;
        $n++ if $a eq $b;
        $n = $n + $a.chars;
        $b = $a ~ "x";
        $i = $i + 1;
    }
    say "cmp=$n,$b";
}

# `eq` of two `~` results, `ne` of a slot and a constant.
{
    my $a = "p"; my $hits = 0; my int $i = 0;
    while $i < 1000 {
        $hits++ if ($a ~ "q") eq ("p" ~ "q");
        $hits++ if $a ne "p";
        $i = $i + 1;
    }
    say "joined-eq=$hits";
}

# Graphemes, not codepoints: a combining mark joins its base.
{
    my $a = "e\x[301]"; my $sum = 0; my int $i = 0;
    while $i < 1000 { $sum = $sum + $a.chars; $a = "o\x[308]" ~ $a; $i = $i + 1 }
    say "graphemes=$sum,", $a.chars, ",", $a.codes;
}

# Equal text built differently: NFC makes `é` one codepoint either way.
{
    my $a = "\x[e9]"; my $b = "e\x[301]"; my $n = 0; my int $i = 0;
    while $i < 500 { $n++ if $a eq $b; $i = $i + 1 }
    say "nfc=$n";
}

# A bail: the Int overflows mid-run, so the iteration that overflows is run
# again by the generic loop from the `Str` values it began with.
{
    my $s = "x"; my $big = 9223372036854775000; my $n = 0; my int $i = 0;
    while $i < 2000 {
        $s = "y" ~ $s;
        $n++ if $s ne "x";
        $big = $big + 1;
        $i = $i + 1;
    }
    say "bail=", $s.chars, ",$n,$big";
}

# A bail in a loop with a counted `.chars` and an `eq` between slots.
{
    my $s = "ab"; my $t = "ab"; my $big = 9223372036854774000; my $len = 0; my $same = 0;
    my int $i = 0;
    while $i < 3000 {
        $len = $len + $s.chars;
        $same++ if $s eq $t;
        $big = $big + 1;
        $s = "c" ~ $s;
        $i = $i + 1;
    }
    say "bail-chars=$len,$same,", $s.chars, ",$big";
}

# An inlined `Str` method (ADR-22513 D3) next to `eq` and an overflow.
{
    my class C { has $.v = "ab"; method m() { $!v ~ "x" } }
    my $o = C.new; my $t = ""; my $big = 9223372036854775000; my $n = 0; my int $i = 0;
    while $i < 2000 {
        $t = $o.m();
        $n++ if $t eq "abx";
        $big = $big + 1;
        $i = $i + 1;
    }
    say "inline=$t,$n,$big";
}

# A user `infix:<eq>` in scope: the kernel declines and the user's runs.
{
    my $calls = 0;
    sub infix:<eq>($x, $y) { $calls++; $x.chars == $y.chars }
    my $a = "ab"; my $n = 0; my int $i = 0;
    while $i < 2000 { $n++ if $a eq "zz"; $i = $i + 1 }
    say "user-eq=$n,$calls";
}

# An `Int` operand of `eq`: compared as text, outside the kernel's list.
{
    my $a = "5"; my $n = 0; my int $i = 0;
    while $i < 2000 { $n++ if $a eq 5; $i = $i + 1 }
    say "int-eq=$n";
}

# A `.chars` of a `Str` with a role mixed in is not a plain `Str`.
{
    my role R { method chars() { 42 } }
    my $a = "ab" but R; my $sum = 0; my int $i = 0;
    while $i < 2000 { $sum = $sum + $a.chars; $i = $i + 1 }
    say "mixin-chars=$sum";
}
