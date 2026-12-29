use Test;
use MONKEY-SEE-NO-EVAL;

# A Pair subscripted by a string with a role and by other keys.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 5;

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

shows Q:to/CODE/, "[7 8]\nTrue\n[7 8]\nTrue\n";
    my role N { }; my $k = "De" but N; my $p = (:De[7, 8]); say $p{$k}; say $p{$k}:exists; say $p.AT-KEY($k); say $p.EXISTS-KEY($k)
    CODE

shows Q:to/CODE/, "7\n[7, 8]\n7\n";
    my role N { }; my $k = "De" but N; my $p = (:De[7, 8]); sub f(%b) { say %b{$k}[0]; say %b{$k}.raku; for %b.kv -> $a, $b { say %b{$a}[0] } }; f($p)
    CODE

shows Q:to/CODE/, "5 => 3\n3\n4\n";
    my role N { }; my $k = 5 but N; my $p = $k => 3; say $p.raku; say $p{5}; my $q = 5 => 4; say $q{$k}
    CODE

shows Q:to/CODE/, "IntStr.new(5, \"5\") => 6\n6\n6\n4\n1\n1\n";
    my $p = <5> => 6; say $p.raku; say $p<5>; say $p{5}; my $q = De => 4; say $q{<De>}; my $r = "5" => 1; say $r{<5>}; say $r{5}
    CODE

shows Q:to/CODE/, "3\nany(3, Nil)\n";
    my $p = now.Date => 3; say $p{now.Date}; say (De => 3){"De" | "x"}
    CODE
