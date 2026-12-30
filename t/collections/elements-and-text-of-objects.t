use Test;
use MONKEY-SEE-NO-EVAL;

# Objects of Hash and Array subclasses as text, lists through supplies and channels, the value a grammar parses, types made at run time (#25612).
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 64;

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

shows Q«my grammar G { token TOP { \d+ } }; say G.parse(12).orig.^name»,
    "Int\n";
shows Q«my grammar G { token TOP { \d+ } }; say G.parse(12).orig.raku; say G.subparse(12).orig.^name»,
    "12\nInt\n";
shows Q«my grammar G { token TOP { \d+ } }; G.parse(1, 2)»,
    "ERR Too many positionals passed; expected 2 arguments but got 3";
shows Q«my grammar G { token TOP { \d+ } }; say G.parse(12).Str.^name; say G.parse(12).target.^name; say G.parse(12).prematch.^name»,
    "Str\nStr\nStr\n";
shows Q«12 ~~ /\d/; say $/.orig.^name; say 12.match(/\d/).orig.^name»,
    "Int\nStr\n";
shows Q«my class I does Iterable { method iterator { (1,2,3).iterator }; method is-lazy { True } }; say I.new.sort»,
    "(1 2 3)\n";
shows Q«my class I does Iterable { method iterator { (1,2,3).iterator }; method is-lazy { True } }; say I.new.Set»,
    "Set(1 2 3)\n";
shows Q«my class I does Iterable { method iterator { (1,2,3).iterator }; method is-lazy { True } }; say I.new.Bag»,
    "Bag(1 2 3)\n";
shows Q«my class I does Iterable { method iterator { (1,2,3).iterator }; method is-lazy { True } }; say I.new.sum»,
    "6\n";
shows Q«my class I does Iterable { method iterator { (1,2,3).iterator }; method is-lazy { True } }; say I.new.classify(* %% 2)»,
    "ERR Cannot classify a lazy list onto a Hash[Mu,Mu,Any]";
shows Q«my class I does Iterable { method iterator { (1,2,3).iterator }; method is-lazy { True } }; say I.new.reverse»,
    "(I.new)\n";
shows Q«my class I does Iterable { method iterator { (1,2,3).iterator }; method is-lazy { True } }; say I.new.elems»,
    "1\n";
shows Q«my class I does Iterable { method iterator { (1,2,3).iterator } }; my $o = I.new; say $o.classify(* %% 2), $o.sort, $o.Set, $o.sum»,
    "\{False => [1 3], True => [2]}(1 2 3)Set(1 2 3)6\n";
shows Q«my class H is Hash { }; say H.new[1]»,
    "ERR Index out of range. Is: 1, should be in 0..0";
shows Q«my class H is Hash { }; say H.new[0]»,
    "\{}\n";
shows Q«my class H is Hash { }; my $h = H.new; $h<a> = 1; say $h[1]»,
    "ERR Index out of range. Is: 1, should be in 0..0";
shows Q«my class H is Hash { }; say chars(H.new)»,
    "0\n";
shows Q«my class H is Hash { }; say H.new.chars»,
    "0\n";
shows Q«my class H is Hash { }; my $h = H.new; $h<a> = 1; say chars($h), $h.chars, uc($h)»,
    "33A\t1\n";
shows Q«my class H is Hash { }; say H.new.lazy.^name»,
    "Seq\n";
shows Q«my $list = (1,2); say (supply { emit $list }).list.raku»,
    "(\$(1, 2),)\n";
shows Q«my $list = (1,2); say (supply { emit $list }).list.elems; say (supply { emit $list }).List.raku»,
    "1\n(\$(1, 2),)\n";
shows Q«my $list = [1,2]; say Supply.from-list($list,).list.raku; say (supply { emit [1,2] }).list.raku»,
    "(\$[1, 2],)\n([1, 2],)\n";
shows Q«my \T = Metamodel::ClassHOW.new_type(name => "T"); T.^compose; say T.new(x => 3).x»,
    "ERR No such method 'x' for invocant of type 'T'";
shows Q«my role A { method a { 1 } }; my \R = Metamodel::ParametricRoleHOW.new_type(name => "R"); R.^add_role(A); say R.^name»,
    "R\n";
shows Q«my int8 @a = 1, 2; @a[0] = "x"»,
    "ERR Type check failed in assignment to int array element #0; expected int8 but got Str (\"x\")";
shows Q«my class H is Hash { }; my $h = H.new; $h<a> = 1; say $h.lc.raku, $h.flip.raku, $h.comb.raku, $h.contains("a"), $h.index("1").raku, $h.words.raku»,
    "\"a\\t1\"\"1\\ta\"(\"a\", \"\\t\", \"1\").SeqTrue2(\"a\", \"1\").Seq\n";
shows Q«my class H is Array { }; my $h = H.new(1,2); say $h.chars, chars($h), uc($h), $h.flip»,
    "331 22 1\n";
shows Q«my class H is Hash { }; my $h = H.new; $h<a> = 1; say $h ~~ /a/, $h.subst("a","b").raku, $h.substr(0,1), $h.ords, $h.codes»,
    "｢a｣\"b\\t1\"a(97 9 49)3\n";
shows Q«my class H is Map { }; my $h = H.new((a => 1)); say $h.chars, chars($h), uc($h), $h.fmt»,
    "33A\t1a\t1\n";
shows Q«my class H is List { }; my $h = H.new(1,2); say $h.chars, chars($h), uc($h)»,
    "331 2\n";
shows Q«my grammar G { token TOP { <d>+ }; token d { \d } }; say G.parse(12)<d>[0].orig.^name; say G.parse(12).postmatch.raku; say G.parse(12).raku»,
    "Int\n\"\"\nMatch.new(:orig(12), :from(0), :pos(2), :hash(Map.new((:d([Match.new(:orig(12), :from(0), :pos(1)), Match.new(:orig(12), :from(1), :pos(2))])))))\n";
shows Q«my grammar G { token TOP { <a> { say $/.orig.^name } }; token a { \d+ { say $/.orig.^name } } }; G.parse(12)»,
    "Int\nInt\n";
shows Q«my grammar G { token TOP { \d+ } }; say G.parse([1,2].join).orig.raku; say G.parse(1.0).orig.raku; say G.parse(<12>).orig.raku, G.parse(<12>).target.raku»,
    "\"12\"\n1.0\nIntStr.new(12, \"12\")\"12\"\n";
shows Q«my class Act { method TOP($/) { say $/.orig.raku; make 1 } }; my grammar G { token TOP { \d+ } }; say G.parse(12, actions => Act).made»,
    "12\n1\n";
shows Q«my $l = (1,2); my $s = supply { emit $l; emit 3 }; $s.tap({ .raku.say }); say $s.list.raku»,
    "\$(1, 2)\n3\n(\$(1, 2), 3)\n";
shows Q«my $l = (1,2); my $s = Supplier::Preserving.new; $s.emit($l); $s.done; say $s.Supply.list.raku»,
    "(\$(1, 2),)\n";
shows Q«my $l = (1,2); my $s = supply { emit $l }; say (await $s).raku; say $s.Channel.list.raku; say $s.Seq.raku»,
    "\$(1, 2)\n((1, 2),)\n(\$(1, 2),).Seq\n";
shows Q«my $l = (1,2); my $s = supply { emit $l }; say $s.map({ .raku }).list; say $s.grep({True}).list.raku; .raku.say for $s.list»,
    "(\$(1, 2))\n(\$(1, 2),)\n\$(1, 2)\n";
shows Q«my $l = (1,2); say Supply.from-list($l, 3).list.raku; say Supply.from-list(($l, 3)).list.raku; say Supply.from-list($l).list.raku»,
    "(\$(1, 2), 3)\n(\$(1, 2), 3)\n(\$(1, 2),)\n";
shows Q«my $l = (1,2); my $c = Channel.new; $c.send($l); $c.close; say $c.list.raku»,
    "((1, 2),)\n";
shows Q«my $x = 5; my $s = supply { emit $x; $x = 6; emit $x }; say $s.list.raku; my %h = a => 1; say (supply { emit %h }).list.raku; my $h = {a => 1}; say (supply { emit $h }).list.raku»,
    "(5, 6)\n(\{:a(1)},)\n(\$\{:a(1)},)\n";
shows Q«my $l = (1,2); sub f { supply { emit $l } }; for f().list -> $v { say $v.raku }; say f().list.flat.raku; say f().list[0].elems»,
    "\$(1, 2)\n(\$(1, 2),).Seq\n2\n";
shows Q«my $l = (1,2); my $c = Channel.new; $c.send($l); $c.send($l); say $c.receive.raku; $c.close; say $c.list.raku, $c.closed.status»,
    "(1, 2)\n((1, 2),)Kept\n";
shows Q«my $l = (1,2); my $c = Channel.new; $c.send($l); $c.send([1,2]); $c.close; .raku.say for $c.list; »,
    "(1, 2)\n[1, 2]\n";
shows Q«my $l = (1,2); my $c = Channel.new; $c.send($l); say $c.poll.raku; $c.send($l); $c.close; say $c.Supply.list.raku; »,
    "(1, 2)\n((1, 2),)\n";
shows Q«my $l = (1,2); my $c = Channel.new; $c.send($l); $c.close; react { whenever $c { .raku.say } }; »,
    "(1, 2)\n";
shows Q«my $l = (1,2); my $c = Channel.new; $c.send($l); $c.close; say $c.Seq.raku; my @a = $c.list; say @a.raku»,
    "((1, 2),).Seq\n[]\n";
shows Q«my $h = {a=>1}; my $c = Channel.new; $c.send($h); $c.close; say $c.list.raku»,
    "(\{:a(1)},)\n";
shows Q«my uint8 @a = 1; @a[0] = "x"»,
    "ERR Type check failed in assignment to uint array element #0; expected uint8 but got Str (\"x\")";
shows Q«my num32 @a = 1e0; @a[0] = "x"»,
    "ERR Type check failed in assignment to num array element #0; expected num32 but got Str (\"x\")";
shows Q«my byte @a = 1; @a[0] = "x"»,
    "ERR Type check failed in assignment to uint array element #0; expected byte but got Str (\"x\")";
shows Q«my int32 @a; @a[3] = 1.5»,
    "ERR Type check failed in assignment to int array element #3; expected int32 but got Rat (1.5)";
shows Q«my class H is Hash { }; my $h = H.new; $h<a> = 1; say $h.comb.raku, $h.words.raku, $h.lc, $h.codes, $h.ord, $h.trim.raku, $h.split("\t").raku, $h.starts-with("a")»,
    "(\"a\", \"\\t\", \"1\").Seq(\"a\", \"1\").Seqa\t1397\"a\\t1\"(\"a\", \"1\").SeqTrue\n";
shows Q«my class H is Hash { method lc { "own" } }; my $h = H.new; say $h.lc, lc($h), $h.uc.raku»,
    "ownown\"\"\n";
shows Q«my class H is Array { }; my $h = H.new(3,4); say $h.lc, $h.fmt("%d"), $h.join("-"), $h.split(" ").raku, $h.words.raku, $h.lines.raku, $h.contains("3")»,
    "3 43 43-4(\"3\", \"4\").Seq(\"3\", \"4\").Seq(\"3 4\",).SeqTrue\n";
shows Q«my class H is Array { }; my $h = H.new; say $h.chars, $h.uc.raku, $h.ord.raku, $h.trim.raku»,
    "0\"\"Nil\"\"\n";
shows Q«my class I does Iterable { method iterator { (1,2,3).iterator }; method is-lazy { False } }; say I.new.classify(* %% 2).sort»,
    "(False => [1 3] True => [2])\n";
shows Q«my class H is Hash { }; my $h = H.new; $h<a> = 1; say $h ~~ /a/; say $h ~~ /1/; say $h ~~ /b/»,
    "｢a｣\nNil\nNil\n";
shows Q«my class H is Array { }; my $h = H.new(3,4); say $h ~~ /3/; say $h ~~ /5/; say $h.match(/4/)»,
    "｢3｣\nNil\n｢4｣\n";
shows Q«my class H is Array { }; my $h = H.new("ab","c"); say $h ~~ /c/, $h ~~ /"b c"/, [<ab c>] ~~ /"b c"/, <ab c> ~~ /"b c"/»,
    "｢c｣NilNilNil\n";
shows Q«my class H is Map { }; my $h = H.new((a => 1)); say $h ~~ /a/, $h ~~ /1/, Map.new((a => 1)) ~~ /1/»,
    "｢a｣NilNil\n";
shows Q«my class H is Array { method Str { "own" } }; my $h = H.new(3,4); say $h ~~ /own/; say $h ~~ /3/»,
    "Nil\n｢3｣\n";
shows Q«my class H is Hash { }; my $h = H.new; $h<a> = 1; given $h { say /a/.Bool; when /a/ { say "w $/" } }; say so $h ~~ m/a/»,
    "True\nw a\nTrue\n";
