# `.split` by plain strings with Bool adverbs takes a short way around the
# general dispatch, in the interpreter and in compiled method bodies; a list
# attribute as a condition and `.append` of a fresh Seq likewise.
use v6.d;
use Test;

my @seps = "\r\n", "\r", "\n", ",", '"';

class Cutter {
    has @.rows;
    has %.opts;
    has @.seen;
    method cut(Str $s, @by) { $s.split(@by, :v, :skip-empty) }
    method pieces(Str $s) { $s.split(',').elems }
    method keep(Str $s) { @!seen.append: $s.split(','); @!seen.elems }
    method any-rows() { @!rows ?? 'rows' !! 'none' }
    method no-opts() { !%!opts }
    method first-of(Str $s, $on) { $s.split(',', :skip-empty($on)).head }
}

my $c = Cutter.new;
for ^300 {
    $c.cut("a,b\n", @seps); $c.pieces("a,b"); $c.any-rows; $c.no-opts; $c.first-of(",x", True);
}

is-deeply $c.cut("ab,cd,,ef\r\n", @seps).List, ("ab", ",", "cd", ",", ",", "ef", "\r\n"), 'list, :v, :skip-empty';
is-deeply $c.cut("", @seps).List, (), 'an empty text gives nothing to :skip-empty';
is-deeply $c.cut("a\rb\nc", @seps).List, ("a", "\r", "b", "\n", "c"), 'one-character line ends';
is-deeply $c.cut("é,ü", @seps).List, ("é", ",", "ü"), 'a text beyond ASCII';
is-deeply $c.cut("a,b;c", [",", rx/';'/]).map(*.Str).List, ("a", ",", "b", ";", "c"), 'a regex among the separators';
is $c.pieces("a,b,c"), 3, 'one separator';
is $c.first-of(",x", True), 'x', 'an adverb from a variable: on';
is $c.first-of(",x", False), '', 'and off';
is $c.first-of(",x", 1), 'x', 'and one that is no Bool';
throws-like { $c.cut(Str, @seps) }, Exception, 'a type object';

is $c.any-rows, 'none', 'an empty array attribute is false';
$c.rows.push: 0;
is $c.any-rows, 'rows', 'and true with an element';
ok $c.no-opts, 'an empty hash attribute is false';
$c.opts<a> = 0;
nok $c.no-opts, 'and true with a key';

is $c.keep("a,b") ~ $c.keep("c"), "23", 'append of a split';
is-deeply $c.seen, ["a", "b", "c"], 'adds its pieces';

{
    my $s = "ab,cd,ab";
    is-deeply $s.split(",", :k).List, ("ab", 0, "cd", 0, "ab"), ':k';
    is-deeply $s.split((",", "b"), :k).List, ("a", 1, "", 0, "cd", 0, "a", 1, ""), ':k of a list';
    is-deeply $s.split(",", :kv).List, ("ab", 0, ",", "cd", 0, ",", "ab"), ':kv';
    is-deeply $s.split(",", :p).List, ("ab", 0 => ",", "cd", 0 => ",", "ab"), ':p';
    is-deeply $s.split(",", :!v).List, ("ab", "cd", "ab"), ':!v';
    is-deeply $s.split(",", 2, :v).List, ("ab", ",", "cd,ab"), 'a limit';
    is-deeply $s.split(("b", "b,", "")).List, ("a", "cd,a", "") , 'the longest separator wins, an empty one never';
    is-deeply $s.split((",", "c", "d")).List, ("ab", "", "", "", "ab"), 'separators next to each other';
    is-deeply "1a2".split(1, :v).List, ("", 1, "a2").map(*.Str).List, 'a separator that is no Str';
    is-deeply $s.split(()).elems, 0, 'no separator';
    throws-like { $s.split(",", :k, :v) }, X::Adverb, 'adverbs that exclude each other';
    is-deeply $s.split(",", :nonsense).List, ("ab", "cd", "ab"), 'an adverb split does not know';
    is-deeply $s.split(|(",",), :v).List, ("ab", ",", "cd", ",", "ab"), 'a spread argument';
    is $s.split(",").^name, 'Seq', 'the answer is a Seq';
    my $seq = $s.split(",", :v);
    is $seq.elems, 5, 'which can be counted';
}

{
    my @a = 1;
    my $seq = "a,b".split(",");
    @a.append: $seq;
    is @a.elems, 2, 'append of a Seq a variable holds adds one item';
    is-deeply $seq.List, ("a", "b"), 'and leaves it readable';
    my $kept = "a,b".split(",").cache;
    @a.append: $kept;
    is-deeply $kept.List, ("a", "b"), 'a cached one stays';
    my @b;
    @b.append: "x,y".split(",");
    @b[0] = 'z';
    is-deeply @b, ["z", "y"], 'the added elements are containers of the array';
    @b.prepend: "p,q".split(",");
    is-deeply @b, ["p", "q", "z", "y"], 'prepend';
    @b.push: "m,n".split(",");
    is @b.elems, 5, 'push adds the Seq itself';
}

{
    my class MyStr is Str { method split(*@, *%) { 'mine' } }
    is MyStr.new(value => "a,b").split(",", :v), 'mine', "a subclass's own split";
}

{
    my class Own { method split($by, :$v) { "own $by {$v.so}" } }
    is Own.new.split(",", :v), 'own , True', "a class's own split";
}

done-testing;
