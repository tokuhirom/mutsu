use Test;

# What a method reads of an unreified Seq before its row runs (ADR-21132 D3):
# each touch pulls only what the method needs, whether it is called directly
# or by a late-bound name. Outputs measured against rakudo 2026.11.

plan 14;

my class Counting does Iterator {
    has $.n = 0;
    has $.pulled is rw = 0;
    method pull-one {
        return IterationEnd if $!n >= 5;
        $!pulled++;
        $!n++
    }
}

{
    my $it = Counting.new;
    my $s = Seq.new($it);
    ok $s.Bool, 'Seq.new($iterator).Bool is true';
    is $it.pulled, 1, '... after one pull-one';
}

{
    my $it = (1..5).iterator;
    my $s = Seq.new($it);
    is $s.elems, 5, 'Seq.new($range-iterator).elems asks count-only';
    is $it.pull-one, 1, '... and pulls nothing';
}

{
    my $taken = 0;
    my $g = gather { for 1..Inf { $taken++; take $_ } };
    ok $g."so"(), 'a late-bound .so on an infinite gather answers';
    is $taken, 1, '... after running the body to its first take';
}

{
    my $taken = 0;
    my $g = gather { for 1..Inf { $taken++; take $_ } };
    is $g.map(* * 2).head(3).List, (2, 4, 6), '.map streams an infinite gather';
    is $taken, 3, '... pulling only what the head needs';
}

{
    my $g = gather { for 1..Inf { take $_ } };
    is $g.first(* > 3), 4, '.first streams an infinite gather';
}

{
    my $s = (1, 2, 3).map(* + 1);
    $s.iterator;
    throws-like { $s.List }, X::Seq::Consumed, '.iterator consumes the Seq';
}

{
    my $s = (1, 2, 3).map(* + 1);
    $s.List;
    lives-ok { $s.raku }, '.raku on a consumed Seq does not throw';
    my $name = 'Str';
    throws-like { $s."$name"() }, X::Seq::Consumed, 'a late-bound .Str on it does';
}

{
    my $g = gather { for 1..Inf { take $_ } };
    is $g.AT-POS(2), 3, '.AT-POS on an infinite gather pulls a prefix';
}

{
    my $g = gather { take 1; take 2 };
    is $g.lazy.head(2).List, (1, 2), '.lazy streams a gather';
}
