use Test;
use MONKEY-SEE-NO-EVAL;

# A Supply made of a list emits the elements of an array; one made of a Seq emits what the Seq holds.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 52;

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

shows Q«say Supply.from-list(((1, 2), 3).head(3)).grep(/1/).list.raku»,
    "((1, 2),)\n";
shows Q«say Supply.from-list(((1, 2), 3).map({ $_ })).map({ $_ }).list.raku»,
    "((1, 2), 3)\n";
shows Q«say Supply.from-list(((1, 2), 3).map({ $_ })).list.raku»,
    "((1, 2), 3)\n";
shows Q«say Supply.from-list((1, 2), 3).list.raku»,
    "(\$(1, 2), 3)\n";
shows Q«say Supply.from-list((1, 2), 3).map({ $_ }).list.raku»,
    "(\$(1, 2), 3)\n";
shows Q«say Supply.from-list((1, 2), 3).grep({ True }).list.raku»,
    "(\$(1, 2), 3)\n";
shows Q«say Supply.from-list(((1, 2), 3)).grep({ True }).list.raku»,
    "(\$(1, 2), 3)\n";
shows Q«say Supply.from-list([[1, 2], 3]).grep({ True }).list.raku»,
    "(\$[1, 2], 3)\n";
shows Q«say Supply.from-list([[1, 2], 3]).list.raku»,
    "(\$[1, 2], 3)\n";
shows Q«my @a = [1, 2], 3; say Supply.from-list(@a).map({ $_ }).list.raku»,
    "(\$[1, 2], 3)\n";
shows Q«my @a = [1, 2], 3; say Supply.from-list(@a.Seq).map({ $_ }).list.raku»,
    "(\$[1, 2], 3)\n";
shows Q«say Supply.from-list((gather { take (1, 2) })).map({ $_ }).list.raku»,
    "((1, 2),)\n";
shows Q«say ((1, 2), 3).Supply.map({ $_ }).list.raku»,
    "(\$(1, 2), 3)\n";
shows Q«say ((1, 2), 3).Supply.list.raku»,
    "(\$(1, 2), 3)\n";
shows Q«say ((1, 2), 3).map({ $_ }).Supply.list.raku»,
    "(\$(1, 2), 3)\n";
shows Q«say ((1, 2), 3).map({ $_ }).Supply.grep({ True }).list.raku»,
    "(\$(1, 2), 3)\n";
shows Q«say Supply.from-list(((1, 2), 3).Seq).tail(2).list.raku»,
    "((1, 2), 3)\n";
shows Q«say Supply.from-list(((1, 2), 3).Seq).head(2).list.raku»,
    "((1, 2), 3)\n";
shows Q«say Supply.from-list(((1, 2), 3).Seq).sort.list.raku»,
    "((1, 2), 3)\n";
shows Q«say Supply.from-list(((1, 2), 3).Seq).reverse.list.raku»,
    "(3, (1, 2))\n";
shows Q«say Supply.from-list(((1, 2), 3).Seq).unique.list.raku»,
    "((1, 2), 3)\n";
shows Q«say Supply.from-list(((1, 2), 3).Seq).do({ ; }).list.raku»,
    "((1, 2), 3)\n";
shows Q«say (supply { emit (1, 2) }).map({ $_ }).list.raku»,
    "((1, 2),)\n";
shows Q«say (supply { emit (1, 2) }).grep({ True }).list.raku»,
    "((1, 2),)\n";
shows Q«my $l = (1, 2); say (supply { emit $l }).map({ $_ }).list.raku»,
    "(\$(1, 2),)\n";
shows Q«my $l = (1, 2); say (supply { emit $l }).grep({ True }).list.raku»,
    "(\$(1, 2),)\n";
shows Q«my $l = (1, 2); say Supply.from-list(($l, 3).Seq).map({ $_ }).list.raku»,
    "(\$(1, 2), 3)\n";
shows Q«my $l = (1, 2); say Supply.from-list(($l, 3).Seq).grep({ True }).list.raku»,
    "(\$(1, 2), 3)\n";
shows Q«say Supply.from-list(((1, 2), 3).lazy).map({ $_ }).list.raku»,
    "((1, 2), 3)\n";
shows Q«say Supply.from-list(1..3).map({ ($_, 1) }).list.raku»,
    "((1, 1), (2, 1), (3, 1))\n";
shows Q«say Supply.from-list(((1, 2), 3).Seq, 4).map({ $_ }).list.raku»,
    "(\$(((1, 2), 3).Seq), 4)\n";
shows Q«say Supply.from-list(((1, 2), 3).Seq).flat.list.raku»,
    "(1, 2, 3)\n";
shows Q«say Supply.from-list(((1, 2), 3).Seq).start({ $_ }).elems»,
    "Supply.new\n";
shows Q«say Supply.from-list(((1, 2), 3).Seq).Channel.list.raku»,
    "((1, 2), 3)\n";
shows Q«say Supply.from-list(((1, 2), 3).Seq).Seq.raku»,
    "((1, 2), 3).Seq\n";
shows Q«say Supply.from-list(((1, 2), 3).Seq).Promise.result.raku»,
    "3\n";
shows Q«say (Nil, 1).Supply.list.raku»,
    "(Any, 1)\n";
shows Q«say (Nil, 1).map({ $_ }).Supply.list.raku»,
    "(Any, 1)\n";
shows Q«say Supply.from-list((Nil, 1).Seq).list.raku»,
    "(Nil, 1)\n";
shows Q«say ([1, 2], 3).Seq.Supply.list.raku»,
    "(\$[1, 2], 3)\n";
shows Q«say ((1, 2), 3).lazy.Supply.list.raku»,
    "(\$(1, 2), 3)\n";
shows Q«say {a => 1}.Supply.list.raku»,
    "(:a(1),)\n";
shows Q«my @a = 1, 2; @a[3] = 1; say @a.Supply.list.raku»,
    "(1, 2, Any, 1)\n";
shows Q«say (gather { take (1, 2); take 3 }).Supply.list.raku»,
    "(\$(1, 2), 3)\n";
shows Q«say Supply.from-list((1, 2, 3).lazy).list.raku»,
    "(1, 2, 3)\n";
shows Q«my $s = ((1, 2), (3, 4)).Supply; $s.tap({ say .raku }); react { whenever $s -> ($a, $b) { say $a, $b } }»,
    "\$(1, 2)\n\$(3, 4)\n12\n34\n";
shows Q«react { whenever Supply.from-list(((1, 2), (3, 4)).Seq) { .say; for $_ { .say } } }»,
    "(1 2)\n1\n2\n(3 4)\n3\n4\n";
shows Q«react { whenever ((1, 2), (3, 4)).Supply { .say; for $_ { .say } } }»,
    "(1 2)\n(1 2)\n(3 4)\n(3 4)\n";
shows Q«say ((1, 2), (3, 4)).Supply.flat.list.raku»,
    "(1, 2, 3, 4)\n";
shows Q«say ((1, 2), (3, 4)).Supply.batch(2).list.raku»,
    "ERR Too many positionals passed; expected 1 argument but got 2";
shows Q«say ((1, 2), (3, 4)).Supply.classify(*.[0]).list.map({ .key }).raku»,
    "(1, 3).Seq\n";
shows Q«my $n = 0; my Mu $m; my $z := ($m := Proxy.new(FETCH => { $n++; 42 }, STORE => -> $, $v { })); say $n»,
    "0\n";
