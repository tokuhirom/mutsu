use Test;
use MONKEY-SEE-NO-EVAL;

# A user `trait_mod:<will>` handles variables and parameters.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 15;

sub shows(Str $code, Str $expected) {
    my $got = '';
    {
        my $*OUT = class {
            method print(*@a) { $got ~= @a.join; True }
            method say(*@a) { $got ~= @a.map(*.gist).join ~ "\n"; True }
            method flush { True }
        }
        try EVAL $code;
        $got ~= 'ERR ' ~ $!.message.lines[0] if $!;
    }
    is $got, $expected, $code.trim;
}

shows Q:to/CODE/, "Variable\nBlock\nTrue\n";
    multi sub trait_mod:<will>(Variable $r, $b, :$tt!) { say $r.^name; say $b.^name; say $tt }; my $x will tt { 1 }
    CODE

shows Q:to/CODE/, "5\n";
    multi sub trait_mod:<will>(Variable:D $r, &b, :$tt!) { $r.var = 5 }; my $x will tt { 1 }; say $x
    CODE

shows Q:to/CODE/, "h\n5\n";
    multi sub trait_mod:<will>(Variable:D $r, $b, :$tt!) { say "h" }; my $x will tt { 1 } = 5; say $x
    CODE

shows Q:to/CODE/, "4\n5\n";
    multi sub trait_mod:<will>(Variable:D $r, $b, :$tt!) { say $b(3) }; my $x will tt { $_ + 1 } = 5; say $x
    CODE

shows Q:to/CODE/, "6\n(Any)\n";
    multi sub trait_mod:<will>(Variable:D $r, $b, :$tt!) { say $b(3) }; my $x will tt -> $q { $q * 2 }; say $x
    CODE

shows Q:to/CODE/, "\@a\n\%h\n[1 2]\{}\n";
    multi sub trait_mod:<will>(Variable:D $r, $b, :$tt!) { say $r.name }; my @a will tt { 1 } = 1,2; my %h will tt { 1 }; say @a, %h
    CODE

shows Q:to/CODE/, "\$x\na\n";
    multi sub trait_mod:<will>(Variable:D $r, $b, :$tt!) { say $r.name }; sub f { my $x will tt { 1 }; 5 }; say "a"; f; f
    CODE

shows Q:to/CODE/, "ERR Missing block";
    multi sub trait_mod:<will>(Variable:D $r, $b, :$tt!) { say $r.name }; my $x will tt
    CODE

shows Q:to/CODE/, "foo\ntt\n";
    multi sub trait_mod:<will>(Variable:D $r, $b, :$tt!) { say "tt" }; multi sub trait_mod:<is>(Variable:D $r, :$foo!) { say "foo" }; my $x is foo will tt { 1 }
    CODE

shows Q:to/CODE/, "tt\nfoo\n";
    multi sub trait_mod:<will>(Variable:D $r, $b, :$tt!) { say "tt" }; multi sub trait_mod:<is>(Variable:D $r, :$foo!) { say "foo" }; my $x will tt { 1 } is foo
    CODE

shows Q:to/CODE/, "tt\ntt\n";
    multi sub trait_mod:<will>(Variable:D $r, $b, :$tt!) { say "tt" }; my $x will tt { 1 } will tt { 2 }
    CODE

shows Q:to/CODE/, "tt\nbye\n";
    multi sub trait_mod:<will>(Variable:D $r, $b, :$tt!) { say "tt" }; my $x will tt { 1 } will leave { say "bye" }
    CODE

shows Q:to/CODE/, "tt\n(Int)\n";
    multi sub trait_mod:<will>(Variable:D $r, $b, :$tt!) { say "tt" }; my Int $x will tt { 1 }; say $x
    CODE

shows Q:to/CODE/, "tt\ntt\n";
    multi sub trait_mod:<will>(Variable:D $r, $b, :$tt!) { say "tt" }; my ($a, $b) will tt { 1 }
    CODE

shows Q:to/CODE/, "\$x\n";
    multi sub trait_mod:<will>(Parameter:D $r, $b, :$tt!) { say $r.name }; sub f($x will tt { 1 }) { }
    CODE
