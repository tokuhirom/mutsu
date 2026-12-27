use Test;

# `array[int].new` stores plain numbers and strings.
plan 11;

is array[int].new(<3>)[0].^name, 'Int', 'an int array of an allomorph';
is array[int].new(<3 4>).raku, 'array[int].new(3, 4)', '... of several';
is array[num].new(<3e0>).raku, 'array[num].new(3e0)', 'a num array';
is array[str].new(<3>)[0].^name, 'Str', 'a str array';
is array[str].new(<3>)[0], '3', '... has the text';
is array[int].new(:shape(2), <3 4>)[0].^name, 'Int', 'a shaped array';

my $message = 'Can only initialize an int array with an int Range';
throws-like { array[int].new('a'..'c') }, Exception, :$message, 'a range of strings';
throws-like { array[int].new(1.5..3) }, Exception, :$message, 'a range of rationals';
throws-like { array[int].new(1..*) }, Exception, :$message, 'an endless range';
is array[int].new(1..^4), '1 2 3', 'a range of integers';
is array[num].new(1e0..3e0), '1 2 3', 'a num array takes any range';
