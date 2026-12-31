use Test;
use MONKEY-SEE-NO-EVAL;

# A block after an inner `:=` reaches the outer variable; string ops refuse nqp::null_s.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 69;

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

shows Q«my $y = 20; my $q = 40; (1..2).map({ my $x := $q; once { my $x := $y; }; { $x++ }; 1 }).eager; say "$y $q"»,
    "20 42\n";
shows Q«my $y = 20; my $q = 40; (1..2).map({ my $x := $q; once { my $x := $y; }; if 1 { $x++ }; 1 }).eager; say "$y $q"»,
    "20 42\n";
shows Q«my $y = 20; my $q = 40; (1..2).map({ my $x = 1; once { my $x := $y; }; { $x++ }; $x }).eager.say; say "$y $q"»,
    "(2 2)\n20 40\n";
shows Q«my $y = 20; my $q = 40; for 1..2 { my $x := $q; once { my $x := $y; }; { $x++ }; 1 }; say "$y $q"»,
    "20 42\n";
shows Q«my $y = 20; my $q = 40; (1..2).map({ my $x := $q; { my $x := $y; }; { $x++ }; 1 }).eager; say "$y $q"»,
    "20 42\n";
shows Q«my $y = 20; my $q = 40; (1..2).map({ my $x := $q; if 1 { my $x := $y; }; { $x++ }; 1 }).eager; say "$y $q"»,
    "20 42\n";
shows Q«my $y = 20; my $q = 40; (1..2).map({ my $x := $q; my $r = do { my $x := $y; 5 }; { $x++ }; 1 }).eager; say "$y $q"»,
    "20 42\n";
shows Q«my $y = 20; my $q = 40; (1..2).map({ my $x := $q; for 1..2 { my $x := $y; }; { $x++ }; 1 }).eager; say "$y $q"»,
    "20 42\n";
shows Q«my $y = 20; my $q = 40; (1..2).map({ my $x := $q; try { my $x := $y; }; { $x++ }; 1 }).eager; say "$y $q"»,
    "20 42\n";
shows Q«my $y = 20; my $q = 40; (1..2).map({ my $x := $q; once { my $x; $x := $y; $x++ }; { $x++ }; { my $z = $x; $x++ }; 1 }).eager; say "$y $q"»,
    "21 44\n";
shows Q«my $y = 20; my $q = 40; my &c = { my $x := $q; once { my $x := $y; }; { $x++ }; 1 }; c; c; say "$y $q"»,
    "20 42\n";
shows Q«my $y = 20; my $q = 40; (1..2).map({ my $x := $q; once { my $x = 3; }; { $x++ }; 1 }).eager; say "$y $q"»,
    "20 42\n";
shows Q«use nqp; my sub f($n --> str) { nqp::null_s() }; say nqp::isnull_s(f(1))»,
    "1\n";
shows Q«use nqp; my sub f($n --> str) { return nqp::null_s() }; say nqp::isnull_s(f(1))»,
    "1\n";
shows Q«use nqp; my sub f(--> str) { nqp::null_s() }; my $n = 0; for ^300 { $n += nqp::isnull_s(f) }; say $n»,
    "300\n";
shows Q«use nqp; my sub f($n --> Str) { nqp::null_s() }; say nqp::isnull_s(f(1))»,
    "1\n";
shows Q«use nqp; my class A { method f($n --> str) { nqp::null_s() } }; say nqp::isnull_s(A.f(1))»,
    "1\n";
shows Q«use nqp; my class A { method f($n --> Str) { nqp::null_s() } }; say nqp::isnull_s(A.f(1))»,
    "1\n";
shows Q«use nqp; my class A { method f(--> str) { nqp::null_s() } }; my $n = 0; for ^300 { $n += nqp::isnull_s(A.f) }; say $n»,
    "300\n";
shows Q«use nqp; my sub f(str $n --> str) { $n }; say nqp::isnull_s(f(nqp::null_s))»,
    "1\n";
shows Q«use nqp; my sub f(str $n) { nqp::isnull_s($n) }; my $n = 0; for ^300 { $n += f(nqp::null_s) }; say $n»,
    "300\n";
shows Q«use nqp; my str $s = nqp::null_s; say nqp::chars($s)»,
    "ERR chars requires a concrete string, but got null";
shows Q«use nqp; my str $s = nqp::null_s; say nqp::concat("a", $s)»,
    "ERR concatenate requires a concrete string, but got null";
shows Q«use nqp; my $l := nqp::list_s; nqp::push_s($l, nqp::null_s); say nqp::isnull_s(nqp::atpos_s($l, 0))»,
    "1\n";
shows Q«use nqp; my sub f(Str $x) { nqp::isnull_s($x) }; say f(nqp::null_s)»,
    "1\n";
shows Q«use nqp; say nqp::chars(nqp::null_s)»,
    "ERR chars requires a concrete string, but got null";
shows Q«use nqp; say nqp::concat("a", nqp::null_s)»,
    "ERR concatenate requires a concrete string, but got null";
shows Q«use nqp; say nqp::substr(nqp::null_s, 0, 1)»,
    "ERR substring requires a concrete string, but got null";
shows Q«use nqp; say nqp::index("abc", nqp::null_s)»,
    "ERR index search term requires a concrete string, but got null";
shows Q«use nqp; say nqp::iseq_s("abc", nqp::null_s)»,
    "ERR equal requires a concrete string, but got null";
shows Q«use nqp; say nqp::isne_s("", nqp::null_s)»,
    "ERR equal requires a concrete string, but got null";
shows Q«use nqp; say nqp::iseq_s(nqp::null_s, nqp::null_s)»,
    "ERR equal requires a concrete string, but got null";
shows Q«use nqp; say nqp::uc(nqp::null_s)»,
    "ERR uc requires a concrete string, but got null";
shows Q«use nqp; say nqp::lc(nqp::null_s)»,
    "ERR lc requires a concrete string, but got null";
shows Q«use nqp; say nqp::flip(nqp::null_s)»,
    "ERR flip requires a concrete string, but got null";
shows Q«use nqp; say nqp::ordat(nqp::null_s, 0)»,
    "ERR grapheme_at requires a concrete string, but got null";
shows Q«use nqp; say nqp::split(",", nqp::null_s).elems»,
    "ERR split input requires a concrete string, but got null";
shows Q«use nqp; say nqp::istrue(nqp::null_s)»,
    "0\n";
shows Q«use nqp; say nqp::isfalse(nqp::null_s)»,
    "1\n";
shows Q«use nqp; say nqp::if(nqp::null_s, 1, 2)»,
    "2\n";
shows Q«use nqp; say nqp::eqat("abc", nqp::null_s, 0)»,
    "ERR equal_at requires a concrete string, but got null";
shows Q«use nqp; say nqp::cmp_s("a", nqp::null_s)»,
    "ERR compare requires a concrete string, but got null";
shows Q«use nqp; say nqp::x(nqp::null_s, 3)»,
    "ERR repeat requires a concrete string, but got null";
shows Q«use nqp; say nqp::box_s(nqp::null_s, Str).^name»,
    "Str\n";
shows Q«use nqp; my $a = nqp::null_s; say nqp::isnull_s($a)»,
    "1\n";
shows Q«use nqp; my @a = nqp::null_s; say @a.elems»,
    "1\n";
shows Q«use nqp; my %h; %h<a> = nqp::null_s; say %h.elems»,
    "1\n";
shows Q«use nqp; my multi f(Str $x) { "S" }; my multi f($x) { "A" }; say f(nqp::null_s)»,
    "S\n";
shows Q«use nqp; my multi f(str $x) { "S" }; my multi f($x) { "A" }; say f(nqp::null_s)»,
    "S\n";
shows Q«use nqp; my sub f(Str $x) { 1 }; say f(nqp::null_s)»,
    "1\n";
shows Q«use nqp; say nqp::chars(nqp::getenvhash()<NOPE_X> // "ab")»,
    "2\n";
shows Q«use nqp; say nqp::isnull_s(nqp::shift_s(nqp::list_s(nqp::null_s)))»,
    "1\n";
shows Q«use nqp; say nqp::index(nqp::null_s, "a")»,
    "ERR index search target requires a concrete string, but got null";
shows Q«use nqp; say nqp::rindex(nqp::null_s, "a", 0)»,
    "ERR rindex search target requires a concrete string, but got null";
shows Q«use nqp; say nqp::rindex("abc", nqp::null_s, 0)»,
    "ERR rindex search term requires a concrete string, but got null";
shows Q«use nqp; say nqp::concat(nqp::null_s, "a")»,
    "ERR concatenate requires a concrete string, but got null";
shows Q«use nqp; say nqp::islt_s("abc", nqp::null_s)»,
    "ERR compare requires a concrete string, but got null";
shows Q«use nqp; say nqp::isgt_s("abc", nqp::null_s)»,
    "ERR compare requires a concrete string, but got null";
shows Q«use nqp; say nqp::tc(nqp::null_s)»,
    "ERR tc requires a concrete string, but got null";
shows Q«use nqp; say nqp::fc(nqp::null_s)»,
    "ERR fc requires a concrete string, but got null";
shows Q«use nqp; say nqp::ord(nqp::null_s)»,
    "ERR grapheme_at requires a concrete string, but got null";
shows Q«use nqp; say nqp::split(nqp::null_s, "a").elems»,
    "ERR split separator requires a concrete string, but got null";
shows Q«use nqp; say nqp::escape(nqp::null_s)»,
    "ERR escape requires a concrete string, but got null";
shows Q«use nqp; say nqp::eqat(nqp::null_s, "a", 0)»,
    "ERR equal_at requires a concrete string, but got null";
shows Q«use nqp; say nqp::findcclass(nqp::const::CCLASS_WORD, nqp::null_s, 0, 1)»,
    "ERR find_cclass requires a concrete string, but got null";
shows Q«use nqp; say nqp::replace(nqp::null_s, 0, 1, "a")»,
    "ERR substring requires a concrete string, but got null";
shows Q«use nqp; say nqp::indexic("a", nqp::null_s, 0)»,
    "ERR index ignore case search term requires a concrete string, but got null";
shows Q«use nqp; say nqp::codes(nqp::null_s)»,
    "ERR codes requires a concrete string, but got null";
shows Q«use nqp; my str $x; say nqp::chars($x)»,
    "0\n";
