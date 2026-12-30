use Test;
use MONKEY-SEE-NO-EVAL;

# A regex searches the text of a list element, the elements of an `is Array` or `is Hash` object, and `.grep` with an adverb asks ACCEPTS.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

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

shows Q«my class K is Array { method Str { "own" } }; my $o = K.new(1, 2); say grep(/own/, $o).elems, grep(/1/, $o).elems»,
    "10\n";
shows Q«my class K is Array { method Str { "own" } }; my $o = K.new(1, 2); say first(/own/, $o); say first(/1/, $o)»,
    "[1 2]\nNil\n";
shows Q«my class K is Array { method Str { "own" } }; my $o = K.new(1, 2); say ($o,).grep(/own/).elems, ($o,).grep(/1/).elems»,
    "10\n";
shows Q«my class K is Array { method Str { "own" } }; my $o = K.new(1, 2); say $o ~~ /own/, $o ~~ /1/»,
    "Nil｢1｣\n";
shows Q«my class K is Array { }; my $o = K.new(1, 2); say ($o,).grep(/2/).elems; say $o.grep(/2/).elems»,
    "1\n1\n";
shows Q«my class K is Hash { }; my $o = K.new; $o<ab> = 12; $o<cd> = [3, 4]; say grep(/1/, $o).elems, grep(/ab/, $o).elems, grep(/7/, $o).elems»,
    "110\n";
shows Q«my class K is Hash { }; my $o = K.new; $o<ab> = 12; say $o ~~ /1/; say $o ~~ /ab/»,
    "Nil\n｢ab｣\n";
shows Q«my class K is Hash { }; my $o = K.new; $o<ab> = 12; say ($o,).grep(/12/).elems, ($o,).first(/ab/).defined»,
    "1True\n";
shows Q«my class K is Hash { method Str { "own" } }; my $o = K.new; $o<ab> = 12; say ($o,).grep(/own/).elems, ($o,).grep(/ab/).elems; say $o ~~ /own/, $o ~~ /ab/»,
    "10\nNil｢ab｣\n";
shows Q«my class K is Array { }; my $o = K.new(1, 2); say $o.unival; say $o.univals; say $o.ord; say $o.ords»,
    "NaN\n(1 NaN 2)\n49\n(49 32 50)\n";
shows Q«my class K is Array { }; my $o = K.new; say $o.unival; say $o.ord; say $o.chars»,
    "NaN\nNil\n0\n";
shows Q«my class K is Array { }; say K.new(1, 2).unival»,
    "NaN\n";
shows Q«my class K is Hash { }; my $o = K.new; $o<1> = 2; say $o.unival»,
    "NaN\n";
shows Q«my class K is Array { method iterator { (7, 8).iterator } }; my $o = K.new(1, 2); say $o ~~ /7/, $o ~~ /1/»,
    "｢7｣Nil\n";
shows Q«my class K is Hash { method keys { ("zz",) } }; my $o = K.new; $o<ab> = 12; say $o ~~ /zz/, $o ~~ /ab/»,
    "｢zz｣Nil\n";
shows Q«my class K is Array { }; my $o = K.new(1, 2); say ($o ~~ m:g/\d/).raku.chars; say +($o ~~ m:g/\d/)»,
    "88\n2\n";
shows Q«my @a = 1, 2; say grep(/1/, $@a).elems; say (@a,).grep(/2/).elems; say (@a,).first(/1/)»,
    "1\n1\n[1 2]\n";
shows Q«my %h = ab => 12; say (%h,).grep(/12/).elems; say (%h,).grep(/ab/).elems; say grep(/12/, $%h).elems»,
    "1\n1\n1\n";
shows Q«my class K is Array { method Str { "own" } }; my $o = K.new(1, 2); given $o { when /own/ { say "s" }; when /1/ { say "e" } }»,
    "e\n";
shows Q«my @a = 1, 2; say (@a,).grep(/"1 2"/).elems»,
    "1\n";
shows Q«my @a = 1, 2; say (@a,).first(/"1 2"/)»,
    "[1 2]\n";
shows Q«my @a = 1, 2; say (@a,) ~~ /"1 2"/»,
    "｢1 2｣\n";
shows Q«my @a = [1, 2], [3, 4]; say @a.grep(/^1/).raku, @a.grep(/^3" "4$/).raku»,
    "(\$[1, 2],).Seq(\$[3, 4],).Seq\n";
shows Q«my @a = [1, 2], [3, 4]; say @a.grep(/^2/).raku»,
    "().Seq\n";
shows Q«my @a = [1, 2], [3, 4]; say @a.first(/^2/).raku»,
    "Nil\n";
shows Q«my %h = a => [1, 2]; say %h.grep(/1/).raku; say %h.grep(/a/).raku; say %h.grep(/^a\t1/).raku»,
    "(:a(\$[1, 2]),).Seq\n(:a(\$[1, 2]),).Seq\n(:a(\$[1, 2]),).Seq\n";
shows Q«my %h = a => 1; say (%h,).grep(/a\t1/).elems; say (%h,).grep(/^a$/).elems»,
    "1\n0\n";
shows Q«say ((1, 2), (3, 4)).grep(/"1 2"/).raku; say ((1, 2), (3, 4)).grep(/^2/).raku»,
    "((1, 2),).Seq\n().Seq\n";
shows Q«say ((1..3), 7).grep(/"1 2"/).raku»,
    "(1..3,).Seq\n";
shows Q«say ((1..3), 7).grep(/^3/).raku»,
    "().Seq\n";
shows Q«say (set(1, 2), 7).grep(/2/).elems; say (bag(1, 1),).grep(/"1(2)"/).elems»,
    "1\n1\n";
shows Q«my @a = [1, 2], [3, 4]; say @a.grep(/^1/, :k).raku, @a.first(/^3/, :k).raku, @a.first(/4/, :end, :k)»,
    "(0,).Seq11\n";
shows Q«my @a = [1, 2], [3, 4]; say grep(/^2/, @a).raku, first(/^2/, @a).raku»,
    "().SeqNil\n";
shows Q«my @a = [1, 2], [3, 4]; .say for @a.grep(/(\d)" "(\d)/, :p); say @a.grep({ $_ ~~ /^2/ }).raku»,
    "(\$[1, 2],).Seq\n";
shows Q«my @a = [1, 2], [3, 4]; @a.grep(/^1/)[0][0] = 9; say @a»,
    "[[9 2] [3 4]]\n";
shows Q«my $s = (1, 2).Seq; say ($s,).grep(/"1 2"/).elems»,
    "1\n";
shows Q«my @a = [1, 2], [3, 4]; say @a.grep(rx:i/^1/).raku; say @a.grep(rx:g/\d/).elems»,
    "ERR Adverb g not allowed on rx";
shows Q«my class K is Hash { method Str { "own" } }; my $o = K.new; $o<ab> = 12; say ($o,).grep(/own/, :k)»,
    "()\n";
shows Q«my @a = [1, 2], [3, 4]; say (@a Z~~ (/^2/, /^4/)).raku; say @a.snip(/2/).raku»,
    "(Match.new(:orig(2), :from(0), :pos(1)), Match.new(:orig(4), :from(0), :pos(1))).Seq\nERR No such method 'snip' for invocant of type 'Array'. Did you mean any of";
shows Q«my class K is Array { }; my $o = K.new(1, 2); say $o.match(/2/); say $o.match(/\d/, :g); $o ~~ s/1/7/; say $o.WHAT, $o»,
    "｢2｣\n(｢1｣ ｢2｣)\n(Str)7 2\n";
shows Q«my @a = "ab", ["cd", "ab"]; say @a.grep(none /ab/).raku; say @a.grep(/ab/ | /zz/).raku»,
    "().Seq\n(\"ab\", \$[\"cd\", \"ab\"]).Seq\n";
shows Q«my @a = [1, 2]; given @a { say "m" when /"1 2"/; say "n" when /^2/ }»,
    "n\n";
shows Q«my %h = a => 1, b => 2; say %h.grep(/^a/).raku, %h.first(/2$/).raku, %h.keys.grep(/a/)»,
    "(:a(1),).Seq:b(2)(a)\n";
shows Q«say (a => 1, b => 2).grep(/1/).raku; say (a => 1, b => 2).grep(/1/, :k).raku»,
    "(:a(1),).Seq\n().Seq\n";
shows Q«my @a = [1, 2], [3, 4]; my @s; say @a.grep(/(\d) { @s.push(~$0) }/, :k).raku; say @s»,
    "(0, 1).Seq\n[1 3]\n";
shows Q«my @s; my $q := (<a1 b2 c3>).grep(/(\d) { @s.push(~$0) }/, :kv); say $q.head(2); say @s»,
    "(0 a1)\n[1]\n";
shows Q«my @a = [1, 2], [3, 4]; say @a.grep(/(\d)" "(\d)/, :p).raku»,
    "().Seq\n";
shows Q«my @a = [1, 2], [3, 4]; say @a.grep(/\d" "\d/, :k).raku»,
    "().Seq\n";
shows Q«my @a = [1, 2], [3, 4]; say @a.grep(/\d" "\d/, :kv).raku»,
    "().Seq\n";
shows Q«my @a = [1, 2], [3, 4]; .say for @a.grep(/\d" "\d/, :k)»,
    "";
shows Q«my @a = [1, 2], [3, 4]; .say for @a.grep(/^3/, :k)»,
    "1\n";
