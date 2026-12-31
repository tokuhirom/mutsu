use Test;
use MONKEY-SEE-NO-EVAL;

# A block that rebinds its own variable leaves the outer variable alone, whether it ran or not; null strings in lists.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 34;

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

shows Q«my $x = 1; my $y = 20; sub f { once { my $x; $x := $y }; $x }; say f, f, $x, $y»,
    "11120\n";
shows Q«my $x = 1; my $y = 20; sub f { once { my $x = 5; $x := $y }; $x }; say f, f, $x, $y»,
    "11120\n";
shows Q«my $x = 1; my $y = 20; sub f { once { my $x = 5; $x := $y }; $x++; $x }; say f, f, f, $x, $y»,
    "234420\n";
shows Q«my $x = 1; my $y = 20; sub f { once { my ($x, $w) := ($y, 2) }; $x }; say f, f, $x, $y»,
    "11120\n";
shows Q«my $x = 1; my $y = 20; sub f { once { my ($x, $w) := ($y, 2) }; $x++; $x }; say f, f, f, $x, $y»,
    "234420\n";
shows Q«my $x = 1; my $y = 20; sub f { once { my ($x, $w) := ($y, 2) }; temp $x = 8; $x++; $x }; say f, f, $x, $y»,
    "99120\n";
shows Q«my $x = 1; my $y = 20; sub f { once { my $x; $x := $y }; temp $x = 8; $x++; $x }; say f, f, $x, $y»,
    "99120\n";
shows Q«my $x = 1; my $y = 20; sub f($n) { if $n { my $x = 5; $x := $y }; $x++; $x }; say f(1), f(0), f(0), $x, $y»,
    "234420\n";
shows Q«my $x = 1; my $y = 20; sub f($n) { if $n { my $x; $x := $y }; $x++; $x }; say f(0), f(1), f(0), $x, $y»,
    "234420\n";
shows Q«my $x = 1; my $y = 20; sub f($n) { if $n { my $x = 5; $x := $y }; $x }; say f(1), f(0), f(0), $x, $y»,
    "111120\n";
shows Q«my $x = 1; my $y = 20; sub f($n) { { my $x = 5; $x := $y; $x++ }; $x++; $x }; say f(1), f(0), f(0), $x, $y»,
    "234423\n";
shows Q«my $y = 20; sub f { my $x = 1; once { my $x = 5; $x := $y }; $x++; $x }; say f, f, $y»,
    "2220\n";
shows Q«my $y = 20; sub f { my $x = 1; { my $x = 5; $x := $y }; $x++; $x }; say f, f, $y»,
    "2220\n";
shows Q«my $x = 1; my $y = 20; my &f = { once { my $x = 5; $x := $y }; $x++; $x }; say f, f, f, $x, $y»,
    "444420\n";
shows Q«my $x = 1; my $y = 20; for ^3 { once { my $x = 5; $x := $y }; $x++ }; say $x, $y»,
    "420\n";
shows Q«my $x = 1; my $y = 20; (^3).map({ once { my $x = 5; $x := $y }; $x++ }).eager.say; say $x, $y»,
    "(1 2 3)\n420\n";
shows Q«my $x = 1; my $y = 20; sub f { for ^2 { my $x = 5; $x := $y; $x++ }; $x++; $x }; say f, f, $x, $y»,
    "23324\n";
shows Q«my $x = 1; my $y = 20; sub f { try { my $x = 5; $x := $y; $x++ }; $x++; $x }; say f, f, $x, $y»,
    "23322\n";
shows Q«my $x = 1; my $y = 20; sub f { do { my $x = 5; $x := $y; $x++ }; $x++; $x }; say f, f, $x, $y»,
    "23322\n";
shows Q«my $x = 1; my $y = 20; sub f { once { my $x = 5; $x := $y }; sub g { $x++ }; g; $x }; say f, f, $x, $y»,
    "23320\n";
shows Q«my $x = 1; my $y = 20; sub f { once { my $x = 5; $x := $y }; my &g = { $x++ }; g; $x }; say f, f, $x, $y»,
    "23320\n";
shows Q«use nqp; say nqp::join(",", nqp::list_s("a", nqp::null_s, "b"))»,
    "a,b\n";
shows Q«use nqp; say nqp::join(",", nqp::list_s(nqp::null_s, "b"))»,
    "b\n";
shows Q«use nqp; my Str $s = nqp::null_s; say $s.^name»,
    "Str\n";
shows Q«use nqp; my str $s = nqp::null_s; my $t = $s; say $t.^name»,
    "Str\n";
shows Q«use nqp; my $s = nqp::null_s; say $s.WHAT.^name»,
    "Str\n";
shows Q«use nqp; my str @a; @a[0] = nqp::null_s; say nqp::isnull_s(@a[0])»,
    "1\n";
shows Q«use nqp; my str @a; @a.push(nqp::null_s); say nqp::isnull_s(@a[0])»,
    "1\n";
shows Q«my $x = 1; my $y = 20; sub f { if 1 { my $x := $y }; $x }; say f; say $x»,
    "1\n1\n";
shows Q«my $x = 1; my $y = 20; sub f { if 1 { my $x; $x := $y; $y++ }; $x++ }; f; say $x, $y»,
    "221\n";
shows Q«my @x = 1; my @y = 20; sub f { if 1 { my @x := @y }; @x }; say f; say @x»,
    "[1]\n[1]\n";
shows Q«my %x = :1a; my %y = :2b; sub f { for 1,2 { my %x := %y; %x<c> = $_ }; %x }; say f; say %x»,
    "\{a => 1}\n\{a => 1}\n";
shows Q«my $x = 1; my $y = 20; sub f { do { my $x = 5; $x := $y; $x++ }; $x }; say f; say $x, $y»,
    "1\n121\n";
shows Q«my $x = 1; my $y = 20; sub f { do { my $x = 5; $x := $y; --$x; $x += 2 }; $x }; say f; say $x, $y»,
    "1\n121\n";
