use Test;

# A loop that stores what a leaf method joining `Str`s returns (ADR-22513
# D3): a loop kernel computes the method's `$!v ~ "x"` inline. Each answer
# must be what the call gives.

plan 9;

class C {
    has $.v = "ab";
    has $.n = 7;
    method m() { $!v ~ "x" }
    method k() { $!v ~ $!n }
    method w() { "<" ~ $!v ~ ">" }
}

{
    my $o = C.new;
    my $t = "";
    my int $i = 0;
    while $i < 3000 { $t = $o.m(); $i = $i + 1; }
    is $t, "abx", 'an attribute and a constant';
}

{
    my $o = C.new(v => "q", n => 42);
    my $t = "";
    my int $i = 0;
    while $i < 3000 { $t = $o.k(); $i = $i + 1; }
    is $t, "q42", 'a Str attribute and an Int attribute';
}

{
    my $o = C.new(v => "z");
    my $t = "";
    my int $i = 0;
    while $i < 3000 { $t = $o.w(); $i = $i + 1; }
    is $t, "<z>", 'a chain of three pieces';
}

{
    my $o = C.new(v => "e");
    my $s = "";
    my int $i = 0;
    while $i < 3000 { $s = $s ~ $o.m(); $i = $i + 1; }
    is $s.chars, 6000, 'the result joined onto a slot';
}

{
    # A non-Str attribute value bails: the generic call answers.
    my $o = C.new(v => 5);
    my $t = "";
    my int $i = 0;
    while $i < 3000 { $t = $o.m(); $i = $i + 1; }
    is $t, "5x", 'an Int in the attribute';
}

{
    my $o = C.new(v => "a");
    my $t = "";
    my $n = 1;
    my int $i = 0;
    while $i < 3000 { $t = $o.m(); $n = $n * 3; $i = $i + 1; }
    is $t, "ax", 'a bailed iteration';
    is $n, 3 ** 3000, 'the rerun computes the big Int';
}

{
    my $o = C.new(v => "a");
    my $t = "";
    my int $i = 0;
    while $i < 3000 {
        $t = $o.m();
        $i = $i + 1;
        $o does role { method m() { "role" } } if $i == 1500;
    }
    is $t, "role", 'a method changed mid-loop is called';
}

{
    my class D { has $.v = "d"; method m() { $!v ~ "!" } }
    my $o = D.new;
    my @out;
    my int $i = 0;
    my $t = "";
    while $i < 3000 { $t = $o.m(); $i = $i + 1; }
    @out.push($t);
    is @out, ["d!"], 'a lexical class';
}
