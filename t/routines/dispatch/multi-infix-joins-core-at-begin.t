use v6;
use Test;
use lib 't/lib';
use MultiInfixJoinsCore;

# The control case of #20131: a module's exported `multi infix:<div>` with no
# `proto` joins the core operator, at parse time as at run time. A call the
# candidates do not take is the core's.

plan 4;

my $at-begin = BEGIN 42 div 9;
is $at-begin, 4, 'a BEGIN after the use still gets the core answer';
is 42 div 9, 4, 'so does the unit\'s own code';
is BEGIN { "a" div "b" }, 'a/b', 'the imported candidate takes its call at BEGIN time';
is "a" div "b", 'a/b', 'and at run time';
