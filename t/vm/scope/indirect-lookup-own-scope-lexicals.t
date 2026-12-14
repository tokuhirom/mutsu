use v6;
# A computed `::($name)` resolves a lexical of the scope it is written in, or
# of a scope enclosing it, as `EVAL` does: the code that runs it (and the code
# declaring it) keeps its lexicals visible by name, without the process-wide
# reflective latch that put every `my` of every other routine on the slow
# store (#18020).
use Test;
plan 6;

sub own-param(Int $q) { my $s = '$q'; ::($s) }
is own-param(21), 21, 'a parameter of the running routine';

{
    my $x = 9;
    my $n = '$x';
    is ::($n), 9, 'a lexical of the running block';
}

my $unit-var = 3;
sub reads-unit { my $s = '$unit-var'; ::($s) }
is reads-unit(), 3, 'a unit lexical from a routine declared beside it';

sub closure-outer { my $y = 7; my $s = '$y'; -> { ::($s) }() }
is closure-outer(), 7, "a closure's enclosing routine lexical";

sub later-assigned { my $z = 1; my $s = '$z'; $z = 5; ::($s) }
is later-assigned(), 5, 'the current value, not the one at declaration';

sub array-var { my @a = 1, 2, 3; my $s = '@a'; ::($s).elems }
is array-var(), 3, 'an array lexical';
