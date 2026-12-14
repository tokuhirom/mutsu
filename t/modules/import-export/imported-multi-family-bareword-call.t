use v6;
use lib 't/lib';
use Test;

# A bareword call of an exported multi family runs its imported dispatcher's
# candidates whether the call goes through the dispatcher value or straight
# by name (#15786): narrowness, named arguments, slurpies, `callsame`, and a
# loop that repeats the call keep rakudo's answers.

plan 19;

use ImportedMultiFamilyCall;
use ImportedMultiFamilyCaller;

my @k;
is ins(@k, 1), "two", 'arity two, no named argument';
is ins(@k, 1, :force), "force-two", 'a named argument picks the defaulted candidate';
is ins(@k, 1, :pos(not-found())), "pos-two", 'a required named argument';
is ins(@k, 1, 2, 3, :force), "also(2)!<", 'a slurpy candidate with a named Callable default';
is ins(@k, 1, 2, :cmp(-> $a, $b { More })), "also(1)?", 'a named Callable argument';
is ins(@k, 1, 2, :pos(not-found())), "pos-also", 'a slurpy candidate with a required named argument';
is (^3).map({ kind($_) }).join(","), "Int,Int,Int", 'narrowest candidate, repeated';
is (1, "a", 1.5).map({ kind($_) }).join(","), "Int,Str,Any", 'each argument type picks its candidate';
is step(3), "Int:Cool", 'callsame reaches the next imported candidate';
is (^200).map({ ins(@k, $_, 1, :force) }).unique.join, "also(1)!<", 'a repeated call keeps its answer';
{
    my multi sub kind(Rat $x) { "Rat" }
    is kind(1.5), "Rat", 'a multi added in an inner scope joins the family';
}

# A native-array candidate is told apart by the array's own type.
my int @ints = 1, 2;
my str @strs = "a";
is nat(@ints, 1), "int", 'an array[int] argument';
is nat(@strs, "a", :force), "str!", 'an array[str] argument with a named argument';
is nat(@k, 1), "any", 'a plain Array falls to the generic candidate';
is (^3).map({ nat($_ %% 2 ?? @ints !! @strs, $_ %% 2 ?? 1 !! "x") }).join(","), "int,str,int",
    'alternating native arrays, repeated';

# The same families called from another module's role.
my $o = class :: does ImportedMultiFamilyCaller { }.new;
is $o.via-ins(@k, 1, 2, :force), "also(1)!<", 'a slurpy candidate from a role method';
is $o.via-ins(@k, 1, :pos(not-found())), "pos-two", 'a required named argument from a role method';
is (^3).map({ $o.via-nat($_ %% 2 ?? @ints !! @k, 1, :force) }).join(","), "int!,any!,int!",
    'a native-array candidate from a role method, repeated';
is $o.via-nat(@strs, "s"), "str", 'array[str] from a role method';
