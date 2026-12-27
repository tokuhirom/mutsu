use Test;

# The pieces of a string and what `xx` repeats are values: the topic of a
# `.map`, `.grep` or `.first` over them is no variable to write to.

plan 21;

dies-ok { "a b".words.map({ $_ ~= "x" }).sink }, '.words';
dies-ok { "ab".comb.map({ $_ ~= "x" }).sink }, '.comb';
dies-ok { "a1 b2".comb(/\w\d/).map({ $_ ~= "x" }).sink }, '.comb with a regex';
dies-ok { "a b".split(" ").map({ s/a/b/ }).sink }, '.split';
dies-ok { "a b".split(/\s/).map({ $_ ~= "x" }).sink }, '.split with a regex';
dies-ok { "a\nb".lines.map({ $_ ~= "x" }).sink }, '.lines';
dies-ok { split(" ", "a b").map({ $_ ~= "x" }).sink }, 'split()';
dies-ok { words("a b").map({ .=uc }).sink }, 'words()';
dies-ok { "a b".words.grep({ $_ ~= "x" }).sink }, '.grep';
dies-ok { "a b".words.first({ $_ ~= "x" }) }, '.first';
dies-ok { (1, 2).List.grep({ $_++ }).sink }, '.List of a literal';

{
    my $x = 1;
    dies-ok { ($x xx 2).map({ $_++ }).sink }, 'xx repeats the value of a variable';
    is $x, 1, '... which is not written';
    my $l = $x xx 2;
    dies-ok { $l.map({ $_++ }).sink }, '... also through a variable';
}

is-deeply "a b".words.map({ my $w = $_; $w ~= "x"; $w }).List, ("ax", "bx"), 'a copy is a variable';
is-deeply "a b".words.map(-> $w is copy { $w ~= "x"; $w }).List, ("ax", "bx"), 'and so is an `is copy` parameter';
is-deeply "a b".words.Array.map({ $_ ~= "x" }).List, ("ax", "bx"), 'an Array of the pieces has containers';

{
    my @a = "a b".split(" ");
    @a.map({ $_ ~= "x" }).sink;
    is-deeply @a, ["ax", "bx"], 'an array that was assigned the pieces';
    my @n = 0 xx 3;
    $_++ for @n;
    is-deeply @n, [1, 1, 1], 'an array that was assigned a repetition';
    my @r = [0] xx 2;
    @r.map({ .push(1) }).sink;
    is-deeply @r, [[0, 1], [0, 1]], 'repeated arrays can change';
}

{
    my class Text { has @.x = 1, 2; method words { @!x } }
    my $t = Text.new;
    $t.words.map({ $_++ }).sink;
    is-deeply $t.x, [2, 3], 'a method of the same name that answers an array';
}
