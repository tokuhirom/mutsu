use v6;
use Test;

# The value adverbs of a subscript on an instance of a class that `is Hash`,
# and the keys of a class that `is Hash[V, K]`.

plan 51;

my class HH is Hash { }
my $h = HH.new;
$h<z> = 1;
$h<a> = 2;
is-deeply $h<z>:p, "z" => 1, ':p';
is-deeply $h<z>:kv, ("z", 1), ':kv';
is-deeply $h<z>:k, "z", ':k';
is-deeply $h<z>:v, 1, ':v';
$h{7} = 1;
is-deeply $h{7}:v, 1, ':v with an Int key';
$h{7}:delete;
is-deeply ($h<z b a>:p).List, ("z" => 1, "a" => 2), 'a slice leaves out a missing key';
is-deeply ($h{*}:k).sort.List, ("a", "z"), ':k of every key';
is-deeply ($h{}:v).sort.List, (1, 2), ':v of a zen slice';
is-deeply $h<b>:v, Empty.List, 'nothing for a missing key';

my %d is HH;
%d<a> = 1;
%d<b> = 2;
is-deeply %d<a>:delete:kv, ("a", 1), ':delete:kv';
is %d.elems, 1, 'the key is gone';

my class HA is Hash { method AT-KEY($k) { "x$k" } }
my $own = HA.new;
$own<a> = 1;
is-deeply $own<a>:v, "xa", 'an AT-KEY of the class is asked';

my class HM is Map { }
my $m = HM.new((a => 1));
is-deeply $m<a>:p, "a" => 1, 'a class that is Map';

my class HK is Hash[Int, Int] { }
my $k = HK.new;
$k{7} = 1;
is $k{7}, 1, 'an Int key of a Hash[Int, Int]';
is-deeply $k{8}, Int, 'a missing one';
ok $k{7}:exists, ':exists';
is-deeply $k{7}:k, 7, ':k is the Int';
$k{7}++;
is $k{7}, 2, '++';
is-deeply $k{7, 8}, (2, Int), 'a slice';
$k{7}:delete;
is $k.elems, 0, ':delete';
my %k is HK;
%k{$_} = $_ * 2 for 1..3;
is-deeply (1..3).map({ %k{$_} }).List, (2, 4, 6), 'a variable declared with `is`';

role N { }
is [5, 6].AT-POS(True), 6, 'Array.AT-POS of a Bool';
is (5, 6).AT-POS(True), 6, 'List.AT-POS';
is (5, 6).Seq.AT-POS(True), 6, 'Seq.AT-POS';
is [5, 6].AT-POS(1 but N), 6, 'an Int with a role mixed in';
my @a = 5, 6;
is @a.AT-POS(True), 6, 'of a variable';
enum E <A B>;
is @a.AT-POS(B), 6, 'an enum value';

%k = ();
%k{7, 8, 9} = 1, 2, 3;
is-deeply %k{7, 8}:delete, (1, 2), 'a slice is deleted';
is %k.elems, 1, 'one key is left';
is-deeply $h<z>:exists:p, "z" => True, ':exists:p of one key';
is-deeply $h<z>:exists:kv, ("z", True), ':exists:kv';
is-deeply $h<none>:exists:p, (), ':exists:p of a missing key';
is-deeply $h<none>:!exists:p, "none" => True, ':!exists:p of a missing key';

my @log;
my class HD is Hash { method DELETE-KEY($k) { @log.push($k); callsame } }
my $d = HD.new;
$d<a> = 3;
is-deeply $d<a>:delete:p, "a" => 3, 'a DELETE-KEY of the class';
is-deeply @log, ["a"], 'is called';
is $d.elems, 0, 'and deletes';

my class HE is Hash { method EXISTS-KEY($k) { @log.push("ex $k"); callsame } }
my $e = HE.new;
$e<a> = 3;
@log = ();
is-deeply $e<a>:p, "a" => 3, 'an EXISTS-KEY of the class';
is-deeply @log, ["ex a"], 'is asked once';

my class Word { method Str { "b" } }
my %words = b => 2;
my $word = Word.new;
%words{$word}++;
is-deeply %words, %(b => 3), '++ under an object key';
is (%words{$word}:p).value, 3, ':p under one';
is (%words{$word}:delete:v), 3, ':delete:v under one';
is %words.elems, 0, 'the key is gone';
is-deeply (%(a => 1)<b>:!exists:p), "b" => True, ':!exists:p of a plain hash';
is-deeply (%(a => 1)<b>:exists:!p), (), ':exists:!p of a missing key';
is-deeply (%(a => 1)<a>:exists:!p), 1, ':exists:!p of a key';

# A slice store past the end of the values stores the container's own default.
my class HI is Hash[Int] { }
my $i = HI.new;
$i<a b> = 1;
is-deeply $i<b>, Int, 'a class over Hash[Int]';
my $t = Hash[Int].new;
$t<a b> = 1;
is-deeply $t<b>, Int, 'Hash[Int] in a scalar';
my $l = Array[Int].new;
$l[0, 1] = 1,;
is-deeply $l[1], Int, 'Array[Int] in a scalar';
my %f is default(3);
%f<a b> = 1;
is %f<b>, 3, 'a hash with `is default`';
my @f is default(3);
@f[0, 1] = 1,;
is @f[1], 3, 'an array with `is default`';
my $n = array[int].new;
$n[0, 1] = 1,;
is $n[1], 0, 'a native array in a scalar';
