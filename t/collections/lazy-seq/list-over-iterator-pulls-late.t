use MONKEY;
use Test;
# A list over an iterator pulls nothing until it is read (#26227).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢my class D does Iterator { has $.pulls = 0; method pull-one { $!pulls++; $!pulls > 2 ?? IterationEnd !! $!pulls } }; my $i = D.new; my $l = List.from-iterator($i); say $i.pulls; say $l.elems; say $i.pulls｣,
    Q｢my class D does Iterator { has $.pulls = 0; method pull-one { $!pulls++; $!pulls > 2 ?? IterationEnd !! $!pulls } }; use nqp; my $i = D.new; my $l = List.from-iterator($i); say nqp::getattr($l, List, '$!todo').defined; say $i.pulls｣,
    Q｢my class D does Iterator { has $.pulls = 0; method is-lazy { False }; method pull-one { $!pulls++; $!pulls > 2 ?? IterationEnd !! $!pulls } }; my $i = D.new; my $l = Seq.new($i).List; say $i.pulls; say $l.is-lazy; say $l.elems; say $i.pulls｣,
    Q｢my class D does Iterator { has $.pulls = 0; method is-lazy { False }; method pull-one { $!pulls++; $!pulls > 2 ?? IterationEnd !! $!pulls } }; my $i = D.new; my $l = List.from-iterator($i); say $l.raku; say $l.raku; say $i.pulls｣,
    Q｢my class D does Iterator { has $.pulls = 0; method is-lazy { False }; method pull-one { $!pulls++; $!pulls > 2 ?? IterationEnd !! $!pulls } }; my $i = D.new; my $l = List.from-iterator($i); say $l[0]; say $i.pulls; say $l[1]; say $l[5].raku; say $i.pulls｣,
    Q｢my class D does Iterator { has $.pulls = 0; method is-lazy { False }; method pull-one { $!pulls++; $!pulls > 2 ?? IterationEnd !! $!pulls } }; my $i = D.new; my $l = Array.from-iterator($i); say $i.pulls; say $l.^name; say $l.raku｣,
    Q｢my class D does Iterator { has $.pulls = 0; method is-lazy { False }; method pull-one { $!pulls++; $!pulls > 2 ?? IterationEnd !! $!pulls } }; my $i = D.new; my $l = List.from-iterator($i); my @a = $l.list; say @a; say $i.pulls; say $l eqv (1, 2); for $l.list { .say }; say $l.Str; say +$l; say ?$l｣,
    Q｢my class D does Iterator { has $.pulls = 0; method is-lazy { False }; method pull-one { $!pulls++; $!pulls > 2 ?? IterationEnd !! $!pulls } }; my $i = D.new; my $l = List.from-iterator($i); say ?$l; say $i.pulls｣,
    Q｢my class D does Iterator { has $.pulls = 0; method is-lazy { False }; method pull-one { $!pulls++; $!pulls > 2 ?? IterationEnd !! $!pulls } }; my $i = D.new; my $l = List.from-iterator($i); sub f(*@a) { @a.elems }; say f($l); say f(|$l); say $l.map(* + 1); say $l.WHAT; say $l.reverse; say $l.join("-")｣,
    Q｢my $c = 0; my $l = (^3).map({ $c++; $_ }).List; say $c; say $l.is-lazy; say $l.elems; say $c｣,
    Q｢my $c = 0; my $l = (gather { for ^3 { $c++; take $_ } }).List; say $c; say $l.is-lazy; say $l.elems; say $c｣,
    Q｢my $c = 0; my $s = Seq.new((^3).map({ $c++; $_ }).iterator); say $c; my $l = $s.List; say $c; say $l.raku; say $c｣,
    Q｢my class D does Iterator { has $.pulls = 0; method pull-one { $!pulls++; $!pulls > 2 ?? IterationEnd !! $!pulls } }; my $i = D.new; my $s = Seq.new($i); say $i.pulls; say $s.is-lazy; say $i.pulls; say $s.raku｣,
);
my @expected = (
    "0\n2\n3\n",
    "True\n0\n",
    "0\nFalse\n2\n3\n",
    "\$(1, 2)\n\$(1, 2)\n3\n",
    "1\n1\n2\nNil\n3\n",
    "3\nArray\n\$[1, 2]\n",
    "[1 2]\n3\nTrue\n1\n2\n1 2\n2\nTrue\n",
    "True\n1\n",
    "1\n2\n(2 3)\n(List)\n(2 1)\n1-2\n",
    "0\nFalse\n3\n3\n",
    "0\nFalse\n3\n3\n",
    "0\n0\n\$(0, 1, 2)\n3\n",
    "0\nFalse\n0\n\$((1, 2).Seq)\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}
