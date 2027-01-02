use MONKEY;
use Test;
# Paths whose :SPEC is a class of the program (#26227).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢my class W is IO::Spec::Win32 { method split(Cool:D $path) { IO::Path::Parts.new("C:", "\\q", "n$path") } }; my $p = IO::Path.new("a", CWD => 'C:\p', SPEC => W); say $p.basename; say $p.dirname; say $p.volume; say $p.parent.Str; say $p.parts.raku｣,
    Q｢my class W is IO::Spec::Unix { method join(|c) { "J" ~ callsame } }; my $p = IO::Path.new("a", CWD => '/p', SPEC => W); say $p.add("b").Str; say $p.child("c").Str; say $p.sibling("d").Str; say $p.add(<x y>).Str; say $p.add("b").SPEC.^name; say $p.add("b").^name｣,
    Q｢my class W is IO::Spec::Win32 { }; my $p = IO::Path.new("a\\b", CWD => 'C:\p', SPEC => W); say $p.absolute; say $p.basename; say $p.dirname; say $p.parent.Str; say $p.add("c").Str; say $p.is-relative; say $p.gist; say $p.raku; say $p.extension; say $p.relative('C:\p')｣,
    Q｢my class W is IO::Spec::Unix { method rel2abs($p, $b?) { "/etc" } }; my $p = IO::Path.new("nope", CWD => '/p', SPEC => W); say $p.d; say $p.e; say $p.f; say $p.Str｣,
    Q｢my class W is IO::Spec::Unix { }; for <. .. a a/b a/.. ../.. / /a /a/b ../a> { my $p = IO::Path.new($_, CWD => '/p', SPEC => W); my $q = IO::Path.new($_, CWD => '/p', SPEC => IO::Spec::Unix); print $p.parent.Str, " ", $p.parent.Str eq $q.parent.Str, " ", $p.absolute eq $q.absolute, "; " }; say 1｣,
    Q｢my class W is IO::Spec::Win32 { }; for <. .. a a\\b a\\.. ..\\.. \\ \\a C:\\a\\b ..\\a C:a> { my $p = IO::Path.new($_, CWD => 'C:\p', SPEC => W); my $q = IO::Path.new($_, CWD => 'C:\p', SPEC => IO::Spec::Win32); print $p.parent.Str, " ", $p.parent.Str eq $q.parent.Str, " ", $p.absolute eq $q.absolute, "; " }; say 1｣,
    Q｢my class W is IO::Spec::Win32 { }; my $*SPEC = W; my $p = IO::Path.new("a\\b", CWD => 'C:\p'); say $p.absolute; say $p.parent(2).Str; say $p.succ.Str; say $p.succ.SPEC.^name; say $p.extension("x").Str｣,
    Q｢my class W is IO::Spec::Unix { method join($v, $d, $b) { "$v|$d|$b" } }; say IO::Path.new(:volume<v>, :dirname<d>, :basename<b>, SPEC => W, CWD => '/p').Str｣,
    Q｢my class W is IO::Spec::Unix { }; my $p = IO::Path.new("x", CWD => '/p', SPEC => W); say $p.IO === $p; say $p ~~ IO::Path; say $p.WHICH eq IO::Path.new("x", CWD => '/p', SPEC => W).WHICH; say "/p/x".IO ~~ $p; say $p.extension.raku; say $p.path; say $p.CWD｣,
    Q｢my class W is IO::Spec::Win32 { }; my $p = IO::Path.new("a\\b\\c", CWD => 'C:\p', SPEC => W); say $p.parent(0).Str; say $p.parent(1).Str; say $p.parent(2).Str; say $p.parent(9).Str; say W.split("a\\b").raku; say IO::Spec::Win32.split("a\\b").raku｣,
    Q｢my class S is Str { }; say (try S.split("a")) // "x"; say (try Any.split("a")) // "x"｣,
);
my @expected = (
    "na\n\\q\nC:\nC:\\q\nIO::Path::Parts.new(\"C:\",\"\\\\q\",\"na\")\n",
    "Ja/b\nJa/c\nJd\nJa/x/y\nW\nIO::Path\n",
    "C:\\p\\a\\b\nb\na\na\na\\b\\c\nTrue\n\"a\\b\".IO\nIO::Path.new(\"a\\\\b\", :SPEC(W), :CWD(\"C:\\\\p\"))\n\na\\b\n",
    "True\nTrue\nFalse\nnope\n",
    ".. True True; ../.. True True; . True True; a True True; a True True; ../../.. True True; / True True; / True True; /a True True; .. True True; 1\n",
    ".. True True; ..\\.. True True; . True True; a True True; a True True; ..\\..\\.. True True; \\ True True; \\ True True; C:\\a True True; .. True True; C:. True True; 1\n",
    "C:\\p\\a\\b\n.\na\\c\nW\na\\b.x\n",
    "v|d|b\n",
    "True\nTrue\nFalse\nTrue\n\"\"\nx\n/p\n",
    "a\\b\\c\na\\b\na\n..\\..\\..\\..\\..\\..\nIO::Path::Parts.new(\"\",\"a\",\"b\")\nIO::Path::Parts.new(\"\",\"a\",\"b\")\n",
    "x\nx\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
