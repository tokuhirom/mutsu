use MONKEY;
use Test;
# `List.from-iterator` does not read a lazy iterator ahead (#26116).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢my class G does Iterator { method is-lazy { True }; method pull-one { say "pull"; die "x" } }; my $l := List.from-iterator(G.new); say "made"; say $l.is-lazy; say $l.^name; say $l.defined; say $l.iterator.is-lazy; say $l ~~ Positional｣,
    Q｢my class G does Iterator { has $.n = 0; method is-lazy { True }; method pull-one { say "pull"; $!n++ } }; my $l := List.from-iterator(G.new); say $l[2]; say $l[1]｣,
    Q｢my class G does Iterator { has $.n = 0; method is-lazy { True }; method pull-one { say "pull"; $!n++ } }; my $a := Array.from-iterator(G.new); say $a.is-lazy; say $a[2]｣,
    Q｢my class G does Iterator { method is-lazy { True }; method pull-one { say "pull"; die "x" } }; sub g { List.from-iterator(G.new) }; my $v = g(); say $v.iterator.is-lazy; say Seq.new(G.new).is-lazy; say G.new.is-lazy; sub h($x) { say $x.is-lazy; my $i := ($x ~~ Positional ?? $x.list !! $x.cache).iterator; $i.is-lazy }; say h(g())｣,
    Q｢my class G does Iterator { has $.n = 0; method is-lazy { True }; method pull-one { say "pull"; $!n++ } }; my $l := Seq.new(G.new).Array; say "made"; say $l.is-lazy; say $l[2]; say $l[1]; say $l.^name;  $l[1] = 7; say $l[1]; my $k := Seq.new(G.new).List; say "made"; say $k.is-lazy; say $k[1]; say $k.^name｣,
);
my @expected = (
    "made\nTrue\nList\nTrue\nTrue\nTrue\n",
    "pull\npull\npull\n2\n1\n",
    "True\npull\npull\npull\n2\n",
    "True\nTrue\nTrue\nTrue\nTrue\n",
    "made\nTrue\npull\npull\npull\n2\n1\nArray\n7\nmade\nTrue\npull\npull\n1\nList\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
