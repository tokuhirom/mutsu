use Test;
use MONKEY-SEE-NO-EVAL;

# Traits after a parenthesized list of attributes.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 14;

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

shows Q:to/CODE/, "\@!M\$(:i, :len(4))\n\@!C\$(:i, :len(4))\nA.new(M => Array[Numeric].new(), C => Array[Numeric].new())\n";
    multi trait_mod:<is>(Attribute $a, :$entry!) { say $a.name, $entry.raku }; my class A { has Numeric (@.M, @.C) is entry(:i,:len(4)); }; say A.new.raku
    CODE

shows Q:to/CODE/, "\$!MBool::True\n\$!CBool::True\nA.new(M => Any, C => 4)\n";
    multi trait_mod:<is>(Attribute $a, :$entry!) { say $a.name, $entry.raku }; my class A { has ($.M, $.C) is rw is entry; }; my $a = A.new; $a.C = 4; say $a.raku
    CODE

shows Q:to/CODE/, "A.new(M => 1, C => 2)\nERR The attribute '\$!C' is required, but you did not provide a value for it.";
    my class A { has ($.M, $.C) is required; }; say A.new(:1M, :2C); say A.new(:1M)
    CODE

shows Q:to/CODE/, "ERR Can't use unknown trait 'is' -> 'nosuch' in an attribute declaration.";
    my class A { has ($.M, $.C) is nosuch; }
    CODE

shows Q:to/CODE/, "A.new\n";
    my class A { has ($.M, $.C) is built(False); }; say A.new(:1M)
    CODE

shows Q:to/CODE/, "1\n";
    my class A { has ($.M, $.C) is DEPRECATED("x"); }; say A.new(:1M).M
    CODE

shows Q:to/CODE/, "ERR The attribute '\$!C' is required because because,";
    my class A { has ($.M, $.C) is required("because"); }; say A.new(:1M)
    CODE

shows Q:to/CODE/, "1\nERR Type check failed in assignment to \$!M; expected Int but got Str (\"a\")";
    my class A { has ($.M, $.C) of Int; }; say A.new(:1M).M; A.new(:M<a>)
    CODE

shows Q:to/CODE/, "A.new(M => Array[Int].new(1), C => (my Int \%))\n";
    my class A { has (@.M, %.C) of Int; }; say A.new(:1M).raku
    CODE

shows Q:to/CODE/, "A.new(M => Buf.new(1,2), C => Buf.new())\n";
    my class A { has (@.M, @.C) is Buf; }; say A.new(M => (1,2)).raku
    CODE

shows Q:to/CODE/, "ERR The attribute '\$!M' is required, but you did not provide a value for it.";
    my class A { has ($!M, $.C) is required is rw; }; say A.new(:1C)
    CODE

shows Q:to/CODE/, "ERR Can't use unknown trait 'will' -> 'foo' in an attribute declaration.";
    my class A { has ($.M, $.C) will foo { 5 }; }; say A.new(:1M)
    CODE

shows Q:to/CODE/, "ERR Variable \$.D used where no 'self' is available";
    my class A { has ($.M, $.C) is required, $.D; }
    CODE

shows Q:to/CODE/, "A.new(M => 4, C => 5)\nERR Type check failed in assignment to \$!M; expected <anon> but got Int (1)";
    my class A { has ($.M where * > 3, $.C) is required; }; say A.new(:4M, :5C).raku; A.new(:1M, :1C)
    CODE
