use MONKEY;
use Test;
# A Junction threads a call through a code variable, `.map(&f)` or a wrapper as
# it does a call by name (#26218).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; sub s(&c, Mu \j) { c(j).raku }; say s(&w, $x), s(&p, $y), s(&m, $x)｣,
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; my &c = &w; say c($x).raku; my $d = &w; say $d($x).raku, $d.($x).raku, $x.&$d.raku｣,
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; say ($x, 2).map(&w).raku; say [$y, 2].map(&p).raku｣,
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; say ($x, 2).grep(&w).elems; say ($x,).first(&w).^name; say ($x, 2)>>.&w.raku｣,
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; sub s(&c, @a) { @a.map({ c($_) }).raku }; say s(&w, [$x, 2]); my %h = k => $x; my &c = &w; say c(%h<k>).raku｣,
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; sub h(&c, Mu \j) { my $r; $r = c(j) for ^400; $r.raku }; say h(&w, $x), h(&p, $y)｣,
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; sub h(&c, @a) { my @r; for ^300 { @r = (); for @a -> $e { @r.push: c($e) } }; @r.raku }; say h(&w, [$x, 2])｣,
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; my &r = sub ($v is raw) { $v.^name }; my &s = sub (\v) { v.^name }; say r($x).raku, s($x).raku; my Mu \j = $x; say r(j).raku, s(j).raku｣,
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; my &t = sub ($a, $b) { $a.^name ~ $b.^name }; say t($x, $y).raku; say t($y, $x).raku; say t($x, 1).raku｣,
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; my &n = sub ($a, :$k) { $a.^name ~ $k.^name }; say n($x, k => $y).raku; say n(1, k => $x).raku｣,
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; my &o = &t.assuming(5); sub t($a, $b) { $a ~ $b.^name }; say o($x).raku｣,
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; my $c = 0; my &f = sub ($v) { $c++; $v }; f($x); f($y); say $c; my &i = sub ($v, $n is rw) { $n++ }; my $n = 0; i($x, $n); say $n｣,
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; multi q(Int $) { "I" }; multi q(Str $) { "S" }; my &c = &q; say c($x).raku; say ($x, 3).map(&q).raku｣,
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; class K { has &.c; method own(Mu \j) { &!c(j) }; method m($v) { $v.^name } }; say K.new(c => &w).own($x).raku; say K.^lookup("m")(K, $x).raku｣,
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; &w.wrap(sub ($v) { "<" ~ $v.^name ~ ">" }); say w($x).raku; my &c = &w; say c($x).raku; say ($x, 2).map(&w).raku｣,
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; &w.wrap(sub (Mu $v) { "<" ~ $v.^name ~ ">" }); say w($x).raku; my &c = &w; say c($x).raku｣,
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; &w.wrap(sub (|c) { "<" ~ callsame().raku ~ ">" }); say w($x).raku｣,
    Q｢my Mu $x = any(1, "x"); my Mu $y = all(1, 2); sub w($v) { $v.^name }; sub p(Int $v) { $v + 1 }; sub m(Mu $v) { $v.^name }; my &b = -> $v { $v.^name }; my &e = { $_.^name }; my &g = -> Any $v { $v.^name }; say b($x), e($x), g($x).raku; say ($x,).map(&g).raku｣,
);
my @expected = (
    "any(\"Int\", \"Str\")all(2, 3)\"Junction\"\n",
    "any(\"Int\", \"Str\")\nany(\"Int\", \"Str\")any(\"Int\", \"Str\")any(\"Int\", \"Str\")\n",
    "(any(\"Int\", \"Str\"), \"Int\").Seq\n(all(2, 3), 3).Seq\n",
    "2\nJunction\n(any(\"Int\", \"Str\"), \"Int\")\n",
    "(any(\"Int\", \"Str\"), \"Int\").Seq\nany(\"Int\", \"Str\")\n",
    "any(\"Int\", \"Str\")all(2, 3)\n",
    "[any(\"Int\", \"Str\"), \"Int\"]\n",
    "any(\"Int\", \"Str\")any(\"Int\", \"Str\")\nany(\"Int\", \"Str\")any(\"Int\", \"Str\")\n",
    "all(any(\"IntInt\", \"StrInt\"), any(\"IntInt\", \"StrInt\"))\nall(any(\"IntInt\", \"IntStr\"), any(\"IntInt\", \"IntStr\"))\nany(\"IntInt\", \"StrInt\")\n",
    "any(all(\"IntInt\", \"IntInt\"), all(\"StrInt\", \"StrInt\"))\nany(\"IntInt\", \"IntStr\")\n",
    "any(\"5Int\", \"5Str\")\n",
    "4\n2\n",
    "any(\"I\", \"S\")\n(any(\"I\", \"S\"), \"I\").Seq\n",
    "any(\"Int\", \"Str\")\nany(\"Int\", \"Str\")\n",
    "any(\"<Int>\", \"<Str>\")\nany(\"<Int>\", \"<Str>\")\n(any(\"<Int>\", \"<Str>\"), \"<Int>\").Seq\n",
    "\"<Junction>\"\n\"<Junction>\"\n",
    "\"<any(\\\"Int\\\", \\\"Str\\\")>\"\n",
    "JunctionJunctionany(\"Int\", \"Str\")\n(any(\"Int\", \"Str\"),).Seq\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
