use Test;

# Each nameless `$` of a declared signature is a variable of its own.

plan 6;

class Point { has $.x }
class Line { has $.from; has $.to }
my $line = Line.new(from => Point.new(x => 1), to => 2);

my (Line $ (:from($) (:$x), :$to)) := \($line);
is-deeply ($x, $to), (1, 2), 'nameless objects at two levels of a bound signature';

my (Int $, Str $, $third) := (1, 'a', 3);
is $third, 3, 'two types with :=';

my (Int $, Str $, $last) = 1, 'a', 4;
is $last, 4, 'two types with =';

throws-like { my (Int $, Str $) = 1, 2 }, X::TypeCheck::Assignment, 'the second type is checked';
throws-like { my (Int $, Str $) := (1, 2) }, X::TypeCheck, 'and with :=';

my ($, ($, $inner)) := (1, (2, 5));
is $inner, 5, 'in a nested group';
