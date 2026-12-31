use Test;
use MONKEY-SEE-NO-EVAL;

# succeed and when in the body of gather, react and once
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 44;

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

shows Q«$_ = 5; my @r = do for 1..2 { succeed; when 6 { } }; say @r.raku»,
    "[Mu, Mu]\n";
shows Q«$_ = 5; my @r = do for 1..2 { succeed 3; when 6 { } }; say @r.raku»,
    "[3, 3]\n";
shows Q«my @r = do for 1..2 { when 2 { succeed }; 7 }; say @r.raku»,
    "[7, Mu]\n";
shows Q«my @r = do for 1..2 { succeed(); when 6 { } }; say @r.raku»,
    "[Mu, Mu]\n";
shows Q«my @r = do for 1..2 { succeed Nil; when 6 { } }; say @r.raku»,
    "[Any, Any]\n";
shows Q«my @r = do for 1..2 { succeed Empty; when 6 { } }; say @r.raku»,
    "[]\n";
shows Q«my @r = (1..2).map({ succeed; when 6 { } }); say @r.raku»,
    "[Mu, Mu]\n";
shows Q«my @r = (1..2).map({ when 2 { succeed }; 5 }); say @r.raku»,
    "[5, Mu]\n";
shows Q«my @r = do for 1..2 { sub { succeed }(); when 6 { } }; say @r.raku»,
    "[Mu, Mu]\n";
shows Q«sub f { succeed }; my @r = do for 1..2 { f; when 6 { } }; say @r.raku»,
    "[Mu, Mu]\n";
shows Q«my @r = do given 1 { when 1 { succeed } }; say @r.raku»,
    "[Mu]\n";
shows Q«my @r = do given 1 { succeed; when 6 { } }; say @r.raku»,
    "[Mu]\n";
shows Q«sub g($_) { succeed; when 6 { } }; say (1, g(1)).raku»,
    "(1, Mu)\n";
shows Q«my @r = do for 1..2 { when 5 { } }; say @r.raku»,
    "[Bool::False, Bool::False]\n";
shows Q«my @r = do for 1..2 { when 1 { } }; say @r.raku»,
    "[Any, Bool::False]\n";
shows Q«my @r = do for 1..2 { default { succeed } }; say @r.raku»,
    "[Mu, Mu]\n";
shows Q«my $i = 0; my @r = do while $i++ < 2 { succeed; when 6 { } }; say @r.raku»,
    "[Mu, Mu]\n";
shows Q«$_ = 5; my @r = gather { take 1; succeed 7; take 2; when 6 { } }; say @r»,
    "[1]\n";
shows Q«$_ = 5; my @r = gather { take 1; try { succeed 7 }; take 2; when 6 { } }; say @r»,
    "[1]\n";
shows Q«$_ = 5; sub f { succeed 7 }; my @r = gather { take 1; f; take 2; when 6 { } }; say @r»,
    "[1]\n";
shows Q«$_ = 5; my @r = gather { take 1; when 5 { take 9; succeed 7; take 3 }; take 2; }; say @r»,
    "[1 9]\n";
shows Q«$_ = 5; my @r = gather { for 1..3 { take $_; succeed 7 if $_ == 2; take 0; when 9 { } } }; say @r»,
    "[1 0 2 3 0]\n";
shows Q«$_ = 5; my @r = gather { take 1; { succeed 7 }; take 2; when 6 { } }; say @r»,
    "[1]\n";
shows Q«$_ = 5; my @r = lazy gather { take 1; succeed 7; take 2; when 6 { } }; say @r[^3]»,
    "(1 (Any) (Any))\n";
shows Q«$_ = 5; my @r = gather { take 1; succeed 7 if 1; take 2; default { } }; say @r»,
    "[1]\n";
shows Q«$_ = 5; my @r = gather { when 5 { take 1; }; take 2; }; say @r»,
    "[1]\n";
shows Q«$_ = 5; my $s = supply { emit 1; succeed 7; emit 2; when 6 { } }; $s.tap({ .say })»,
    "1\n";
shows Q«$_ = 5; say await start { succeed 7; when 6 { } }»,
    "7\n";
shows Q«$_ = 5; my @r = gather { take 1; when 5 { take 9 }; take 2 }; say @r; say "after"»,
    "[1 9]\nafter\n";
shows Q«given 5 { my @r = gather { take 1; succeed 7; take 2; when 6 { } }; say @r; }; say "x"»,
    "[1]\nx\n";
shows Q«$_ = 5; my $l := lazy { succeed 7; when 6 { } }; say $l»,
    "ERR No such method 'lazy' for invocant of type 'Int'. Did you mean any of";
shows Q«$_ = 5; react { succeed 7; when 6 { } }; say "a"»,
    "a\n";
shows Q«$_ = 5; my $c = 0; for 1..2 { $c++; succeed; when 6 { } }; say $c»,
    "2\n";
shows Q«$_ = 5; say (once { succeed 7; when 6 { } })»,
    "7\n";
shows Q«sub g($_) { succeed 4; when 6 { } }; say g(1); say (1, g(1)).raku»,
    "4\n(1, 4)\n";
shows Q«my @a = gather { for 1..3 { when 2 { take "b" }; take $_ } }; say @a»,
    "[1 b 3]\n";
shows Q«my @a = gather for 1..3 { when 2 { take "b" }; take $_ }; say @a»,
    "[1 b 3]\n";
shows Q«sub h { gather { given 5 { when 5 { take 1 } }; take 2 } }; say h»,
    "(1 2)\n";
shows Q«my @a = (gather { $_ = 7; when 7 { take "x"; take "y" }; take "z" }); say @a»,
    "[x y]\n";
shows Q«$_ = 5; my $s = gather { take 0; when 5 { take 1; take 2 }; take 3 }; my $i = $s.iterator; say $i.pull-one for ^4»,
    "0\n1\n2\nIterationEnd\n";
shows Q«$_ = 5; my @r = gather { default { take 1 }; take 2 }; say @r; when 5 { say "in" }; say "not"»,
    "[1]\nin\n";
shows Q«sub f($x) { given $x { when 1 { succeed } default { 3 } } }; say f(1).^name; say f(2)»,
    "ERR Strange text after block (missing semicolon or comma?)";
shows Q«my Int $x = do given 1 { when 1 { succeed } }; say $x»,
    "ERR Type check failed in assignment to \$x; expected Int but got Mu (Mu)";
shows Q«for 1..2 { when 1 { succeed }; say $_ }»,
    "2\n";
