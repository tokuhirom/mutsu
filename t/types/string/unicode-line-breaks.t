use Test;

# #23511: a line of a string ends at any Unicode line break.

plan 26;

my $text = "a\x[85]b\x[2028]c\x[2029]d\x[0B]e\x[0C]f\rg\r\nh\ni";
is-deeply $text.lines.List, <a b c d e f g h i>, '.lines';
is $text.lines(:!chomp).join, $text, '.lines(:!chomp) keeps the breaks';
is $text.lines.elems, 9, 'the number of lines';
is $text.lines(:count), 9, '.lines(:count)';
is-deeply lines($text).List, $text.lines.List, 'lines()';
is-deeply "\x[85]".lines.List, ("",), 'a lone break is one empty line';
is-deeply "a\n\nb\r\r\nc\n".lines.List, ("a", "", "b", "", "c"), 'breaks in a row';
is "\x[a9]\x[20ac]".lines.elems, 1, 'other characters break nothing';

for "\n", "\r\n", "\r", "\x[85]", "\x[2028]", "\x[2029]", "\x[0B]", "\x[0C]" -> $break {
    is "a$break".chomp, "a", ".chomp drops $break.ords()";
}
is "a\n\r".chomp, "a\n", '.chomp drops only one';

is "ab\r\n".chop, "ab", 'CR LF is one character to .chop';
is " x\r\n".chop(2), " ", '... and to .chop($n)';
is chop("a\r\n"), "a", '... and to chop()';

is "a\x[85]b\r c\rd".indent(2), "  a\x[85]  b\r   c\r  d", '.indent sees every line';
is " a\n\n  b\r c".indent(*), "a\n\n b\rc", '.indent(*)';
is " a\n\n  b\r c".indent(-1), "a\n\n b\rc", '.indent(-1)';

my @chomped;
react whenever Supply.from-list("a\x[85]b\rc", "d\r", "\ne\x[0B]f").lines { @chomped.push($_) }
is-deeply @chomped, ["a", "b", "cd", "e", "f"], 'Supply.lines';
my @whole;
react whenever Supply.from-list("a\x[85]b\rc", "d\r", "\ne\x[0B]f").lines(:!chomp) { @whole.push($_) }
is-deeply @whole, ["a\x[85]", "b\r", "cd\r\n", "e\x[0B]", "f"], 'Supply.lines(:!chomp)';

my $path = $*TMPDIR.add("unicode-line-breaks-$*PID.txt");
LEAVE $path.unlink;
$path.spurt("a\x[85]b\n");
is-deeply $path.lines.List, ("a\x[85]b",), 'a file is split at its :nl-in';
