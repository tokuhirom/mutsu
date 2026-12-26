use Test;

# A list where `.words`, `.lines`, `.comb` and `.split` take a limit counts its
# elements, and a list at the end of a sequence is read when it has not been yet.

plan 24;

my @s = 1, 2;

is-deeply "a b c".words(@s).List, <a b>, '.words with an Array';
is-deeply "a b c".words(@s.map({ $_ })).List, <a b>, '.words with a .map';
is-deeply "a b c".words(1..2).List, <a b>, '.words with a Range';
is-deeply "a\nb\nc".lines(@s).List, <a b>, '.lines with an Array';
is-deeply "a\nb\nc".lines(@s.map({ $_ })).List, <a b>, '.lines with a .map';
is-deeply "ababab".comb("a", @s).List, <a a>, '.comb of a text with an Array';
is-deeply "ababab".comb(/a/, @s.map({ $_ })).List, <a a>, '.comb of a regex with a .map';
is-deeply "ababab".comb(1, @s).List, <a b>, '.comb of a size with an Array';
is-deeply "abcabcab".split("b", @s).List, <a cabcab>, '.split with an Array';
is-deeply words("a b c", @s).List, <a b>, 'the sub words';
is-deeply lines("a\nb\nc", @s).List, <a b>, 'the sub lines';
is-deeply comb("a", "ababab", @s).List, <a a>, 'the sub comb';
is-deeply split("b", "abcabcab", @s).List, <a cabcab>, 'the sub split';
is-deeply "a b c".words.List, <a b c>, '.words without a limit';
is-deeply "a b c".words(2).List, <a b>, '.words with a number';
is-deeply "abab".comb("a").List, <a a>, '.comb without a limit';

my @e = 3, 7, 8;
is-deeply (1 ... @e.map({ $_ })).List, (1, 2, 3, 7, 8), 'a sequence up to a .map';
is-deeply (1 ...^ @e.map({ $_ })).List, (1, 2, 7, 8), '... without its end';
is-deeply (1 ... @e.grep(* > 5)).List, (1, 2, 3, 4, 5, 6, 7, 8), 'a sequence up to a .grep';
is-deeply (1 ... gather { take 3; take 9 }).List, (1, 2, 3, 9), 'a sequence up to a gather';
is-deeply (1, 3 ... (5, 9, 9).map({ $_ })).List, (1, 3, 5, 9, 9), 'with a step';
my $kept = @e.map({ $_ });
is-deeply (1 ... $kept).List, (1, 2, 3, 7, 8), 'a Seq in a variable';
is-deeply (1 ... @e).List, (1, 2, 3, 7, 8), 'an Array, as before';
is-deeply (1 ... *).head(3).List, (1, 2, 3), 'and one without an end';
