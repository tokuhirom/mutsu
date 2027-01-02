use Test;

# Type tests, junctions of types and shadowable terms inside routines that run
# often enough to be compiled: every call answers as the first one does.

plan 9;

class Odd { method ACCEPTS($x) { $x ~~ Int:D && $x % 2 } }
class Point { has $.x }
subset Small of Int:D where * < 10;
role Shape[::T] { method t { T } }

sub words($v) {
    join ' ',
        $v ~~ Array ?? 'Array' !! '-', $v ~~ List ?? 'List' !! '-',
        $v ~~ Positional ?? 'Pos' !! '-', $v ~~ Hash ?? 'Hash' !! '-',
        $v ~~ Associative ?? 'Assoc' !! '-', $v ~~ Seq ?? 'Seq' !! '-',
        $v ~~ Iterable ?? 'Iter' !! '-', $v ~~ Cool ?? 'Cool' !! '-',
        $v ~~ Any:D ?? 'D' !! '-', $v ~~ Any:U ?? 'U' !! '-',
        $v ~~ Array:D ?? 'AD' !! '-', $v ~~ Array:U ?? 'AU' !! '-',
        $v ~~ Small ?? 'Small' !! '-', $v ~~ Odd ?? 'Odd' !! '-',
        $v ~~ Point ?? 'Point' !! '-', $v ~~ Numeric ?? 'Num' !! '-'
}
sub params($v) {
    join ' ',
        $v ~~ Array[Int] ?? 'AI' !! '-', $v ~~ Positional[Int] ?? 'PI' !! '-',
        $v ~~ Hash[Int] ?? 'HI' !! '-', $v ~~ Shape[Int] ?? 'SI' !! '-',
        $v ~~ Shape ?? 'S' !! '-'
}
sub junctions($v) {
    join ' ',
        so($v ~~ Int | Str), so($v ~~ (Array | Hash)), so($v ~~ Int & Cool),
        so($v ~~ none(Int, Str)), so($v ~~ one(Int, Cool)), ?($v ~~ Array:D | List:D)
}
sub elements(@v) { so(all(@v) ~~ Int) ~ ' ' ~ so(any(@v) ~~ Str) ~ ' ' ~ so(none(@v) ~~ Rat) }
sub negated($v) { so($v !~~ Array) ~ ' ' ~ so($v !~~ Int | Str) }
sub truth($v) { if $v ~~ Array { return True } else { return False } }

my Int @ints = 1, 2;
my Int %ints = a => 1;
my @values = [1, 2], (1, 2), {a => 1}, 5, 12, 3, "s", 1.5, 2e0, Array, Int, Any, Point.new(x => 1), Point,
    @ints, %ints, (5 but Shape[Int]), (5 but Shape[Str]), (1..3), Nil, (a => 1);

sub steady(&code, $name) {
    my @first = @values.map({ code($_).raku });
    my $bad = 0;
    for ^400 { for @values.kv -> $i, $v { $bad++ if code($v).raku ne @first[$i] } }
    is $bad, 0, "$name: later calls answer as the first";
    @first
}

my @w = steady &words, 'types';
my @p = steady &params, 'parameterized types';
my @j = steady &junctions, 'junctions of types';
my @n = steady &negated, 'negated';
is [@w, @p, @j, @n].map(*.List).flat.join("\n"), Q:to/END/.chomp, 'the answers';
    "Array List Pos - - - Iter Cool D - AD - - - - -"
    "- List Pos - - - Iter Cool D - - - - - - -"
    "- - - Hash Assoc - Iter Cool D - - - - - - -"
    "- - - - - - - Cool D - - - Small Odd - Num"
    "- - - - - - - Cool D - - - - - - Num"
    "- - - - - - - Cool D - - - Small Odd - Num"
    "- - - - - - - Cool D - - - - - - -"
    "- - - - - - - Cool D - - - - - - Num"
    "- - - - - - - Cool D - - - - - - Num"
    "Array List Pos - - - Iter Cool - U - AU - - - -"
    "- - - - - - - Cool - U - - - - - Num"
    "- - - - - - - - - U - - - - - -"
    "- - - - - - - - D - - - - - Point -"
    "- - - - - - - - - U - - - - Point -"
    "Array List Pos - - - Iter Cool D - AD - - - - -"
    "- - - Hash Assoc - Iter Cool D - - - - - - -"
    "- - - - - - - Cool D - - - Small Odd - Num"
    "- - - - - - - Cool D - - - Small Odd - Num"
    "- - Pos - - - Iter Cool D - - - - - - -"
    "- - - - - - - - - U - - - - - -"
    "- - - - Assoc - - - D - - - - - - -"
    "- - - - -"
    "- - - - -"
    "- - - - -"
    "- - - - -"
    "- - - - -"
    "- - - - -"
    "- - - - -"
    "- - - - -"
    "- - - - -"
    "- - - - -"
    "- - - - -"
    "- - - - -"
    "- - - - -"
    "- - - - -"
    "AI PI - - -"
    "- - HI - -"
    "- - - SI S"
    "- - - - S"
    "- - - - -"
    "- - - - -"
    "- - - - -"
    "False True False True True True"
    "False False False True True True"
    "False True False True True False"
    "True False True False False False"
    "True False True False False False"
    "True False True False False False"
    "True False False False True False"
    "False False False True True False"
    "False False False True True False"
    "False True False True True False"
    "True False True False False False"
    "False False False True False False"
    "False False False True False False"
    "False False False True False False"
    "False True False True True True"
    "False True False True True False"
    "True False True False False False"
    "True False True False False False"
    "False False False True True False"
    "False False False True False False"
    "False False False True False False"
    "False True"
    "True True"
    "True True"
    "True False"
    "True False"
    "True False"
    "True False"
    "True True"
    "True True"
    "False True"
    "True False"
    "True True"
    "True True"
    "True True"
    "False True"
    "True True"
    "True False"
    "True False"
    "True True"
    "True True"
    "True True"
    END

my $bad = 0;
for ^600 {
    $bad++ unless elements([1, 2, 3]) eq 'True False True';
    $bad++ unless elements([1, "a", 1.5]) eq 'False True False';
    $bad++ unless elements([]) eq 'True False True';
}
is $bad, 0, 'a junction of elements on the left';

$bad = 0;
for ^600 { $bad++ unless truth([1]) === True && truth(5) === False }
is $bad, 0, '`return True`';

# A class changed after the routine is compiled.
sub odd($v) { $v ~~ Odd }
my $before = so odd(4);
odd(4) for ^600;
use MONKEY-TYPING;
augment class Odd { method later { 1 } }
is "$before {so odd(4)} {so odd(3)}", 'False False True', 'a class with its own ACCEPTS, augmented';

# An import that takes a keyword over holds in its block only.
sub own($v) { if $v ~~ Int { return True } else { return False } }
my @answers;
@answers[0] = own(5) for ^600;
{
    use lib 't/lib';
    use HookKeywordTerm;
    sub taken($v) { if $v ~~ Int { return True } else { return False } }
    @answers[1] = taken(5) for ^600;
}
@answers[2] = own(5) for ^600;
is @answers.raku, '[Bool::True, 42, Bool::True]', 'a term that an import takes over';
