use MONKEY;
use Test;
# A List over an iterator that never ends pulls only what its reader takes, also
# through the `Seq` and the iterator it hands out.

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say ($l.Seq.head(3)).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say ($l.Seq[2]).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say (do { my $s = $l.Seq; 1 }).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say (do { my @r; for $l.Seq { last if $_ > 2; @r.push($_) }; @r }).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say ($l.Seq.iterator.pull-one).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say (do { my $i = $l.iterator; ($i.pull-one, $i.pull-one) }).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say ($l.Seq.map(* + 1).head(2)).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say (($l.Seq.head(2), $l.Seq.head(3), $l.head(4))).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say ($l.map(* + 1).head(2)).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say ($l.grep(* > 1).head(2)).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say ($l.first(* > 2)).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say ($l.AT-POS(2), $l.EXISTS-POS(3)).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say ($l.skip(2).head(2)).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say ($l.kv.head(3)).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say ($l.batch(2).head(2)).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say ($l.List.head(2)).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say ($l.Seq.is-lazy).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = Seq.new(I.new).List; say ($l.Seq.head(3)).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = Seq.new(I.new).List; say ($l.Seq[2]).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = Seq.new(I.new).List; say (do { my $s = $l.Seq; 1 }).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say (Seq.new(I.new).values.head(3)).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say (do { my ($p, $q) = $l; ($p, $q) }).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say (do { my $r; for @$l { $r = $_; last }; $r }).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say ($l.flat.head, $l.unique.head, $l.pairs.head).raku; say $n｣,
    Q｢my $n = 0; my class I does Iterator { has $.i = 0; method pull-one { $n++; $n > 20 ?? die("read on") !! $!i++ } }; my $l = List.from-iterator(I.new); say ($l.List[1]).raku; say $n｣,
);
my @expected = (
    "(0, 1, 2).Seq\n3\n",
    "2\n3\n",
    "1\n0\n",
    "[0, 1, 2]\n4\n",
    "0\n1\n",
    "(0, 1)\n2\n",
    "(1, 2).Seq\n2\n",
    "((0, 1).Seq, (0, 1, 2).Seq, (0, 1, 2, 3).Seq)\n4\n",
    "(1, 2).Seq\n2\n",
    "(2, 3).Seq\n4\n",
    "3\n4\n",
    "(2, Bool::True)\n4\n",
    "(2, 3).Seq\n4\n",
    "(0, 0, 1).Seq\n2\n",
    "((0, 1), (2, 3)).Seq\n4\n",
    "(0, 1).Seq\n2\n",
    "Bool::False\n0\n",
    "(0, 1, 2).Seq\n3\n",
    "2\n3\n",
    "1\n0\n",
    "(0, 1, 2).Seq\n3\n",
    "(0, 1)\n2\n",
    "0\n1\n",
    "(0, 0, 0 => 0)\n1\n",
    "1\n2\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
