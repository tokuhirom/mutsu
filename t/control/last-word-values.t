use v6.e.PREVIEW;
use Test;
use MONKEY-SEE-NO-EVAL;

# What may follow last and next as their value (v6.e): any term, also one that a
# declarator, a prefix or a keyword-like listop opens.

plan 51;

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

shows Q«my $*z = 1; my @r = do for 1..3 { last do { 5 } if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Int 5\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last my $q = 5 if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Int 5\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last our $qq = 5 if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Int 5\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last state $q = 5 if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Int 5\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last constant qz = 5 if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Int 5\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last anon sub { 5 } if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Sub sub \{ }\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last sub { 5 } if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Sub sub \{ }\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last method { 5 } if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Method \n";
shows Q«my $*z = 1; my @r = do for 1..3 { last try { 5 } if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Int 5\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last try 5 if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "0 Any (Any)\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last gather { take 5 } if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Seq (5)\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last supply { emit 5 } if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Supply Supply.new\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last quietly { 5 } if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Int 5\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last quietly 5 if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "0 Any (Any)\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last eager 5 if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "0 Any (Any)\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last lazy 5 if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "1 Any (Any)\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last once { 5 } if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Int 5\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last last if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "1 Any (Any)\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last next if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Int 3\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last last 5 if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Int 5\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last not 5 if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Bool False\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last role { } if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 <anon|1> (<anon|1>)\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last enum <a b> if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Map Map.new((a => 0, b => 1))\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last INIT { 5 } if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Int 5\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last react { } if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Any (Any)\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last sink 5 if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "1 Any (Any)\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last hyper (1,2) if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "1 Any (Any)\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last minmax 5 if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Range 5..5\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last rx/a/ if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Regex rx/a/\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last q[a] if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Str a\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last qw[a b] if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 List (a b)\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last m/a/ if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Any (Any)\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last \5 if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 Capture \\(5)\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last «a b» if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 List (a b)\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last say 5 if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "5\n2 Bool True\n";
shows Q«my $*z = 1; my @r = do for 1..3 { last subset F where 5 if $_ == 2; $_ }; say @r.elems, " ", @r[1].^name, " ", (try @r[1].gist // "").Str.subst(/\d ** 6..*/,"N",:g)»,
    "2 F (F)\n";
shows Q«my @r = do for 1..3 { last say 5 if $_ == 2; $_ }; say @r»,
    "5\n[1 True]\n";
shows Q«sub foo($x) { $x }; my @r = do for 1..3 { last foo 5 if $_ == 2; $_ }; say @r»,
    "[1 5]\n";
shows Q«my @r = do for 1..3 { last \(5) if $_ == 2; $_ }; say @r»,
    "[1 \\(5)]\n";
shows Q«my @r = do for 1..3 { last «a b» if $_ == 2; $_ }; say @r»,
    "[1 (a b)]\n";
shows Q«my @r = do for 1..3 { last <a b> if $_ == 2; $_ }; say @r»,
    "[1 (a b)]\n";
shows Q«my @r = do for 1..3 { last elems [1,2] if $_ == 2; $_ }; say @r»,
    "[1 2]\n";
shows Q«my @r = do for 1..3 { last q[a] if $_ == 2; $_ }; say @r»,
    "[1 a]\n";
shows Q«my @r = do for 1..3 { last -> $x { 5 } if $_ == 2; $_ }; say @r.elems»,
    "2\n";
shows Q«my @r = do for 1..3 { last * + 1 if $_ == 2; $_ }; say @r.elems»,
    "2\n";
shows Q«my @r = do for 1..3 { last &say if $_ == 2; $_ }; say @r.elems»,
    "2\n";
shows Q«my @r = do for 1..3 { last print "q" if $_ == 2; $_ }; say @r»,
    "q[1 True]\n";
shows Q«my @r = do for 1..3 { last put "q" if $_ == 2; $_ }; say @r»,
    "q\n[1 True]\n";
shows Q«my @r = do for 1..3 { last note "q" if $_ == 2; $_ }; say @r»,
    "[1 True]\n";
shows Q«my @r = do for 1..3 { last cache 1,2 if $_ == 2; $_ }; say @r»,
    "[1 [1 2]]\n";
shows Q«my @r = do for 1..3 { next say 5 if $_ == 2; $_ }; say @r»,
    "5\n[1 True 3]\n";
