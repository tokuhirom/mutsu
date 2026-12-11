use Test;

# #20975: `augment` is applied while the enclosing code compiles, so code that
# runs before the `augment` statement already sees what it adds.
plan 5;
role R { method from-role { "role" } }
sub run(&c) { c() }
is "early".hi, 'hi aug', 'a method added by a later augment is there before it runs';
is "early".from-role, 'role', 'a role composed by a later augment is there too';
run {
    use MONKEY-TYPING;
    augment class Str { method hi { "hi aug" } }
    augment class Str { also does R; }
};
is "late".hi, 'hi aug', 'and after it';
my $count = 0;
for ^3 { use MONKEY-TYPING; augment class Int { method twice { self * 2 } }; $count++ }
is 4.twice, 8, 'an augment in a loop body applies once';
is $count, 3, 'the loop body still runs every iteration';
