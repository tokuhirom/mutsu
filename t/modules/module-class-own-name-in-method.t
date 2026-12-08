use Test;

# Inside its own class, a type's name is that type, also when the code calling
# the method imported another type of the same name (#20529).

plan 4;

use lib 't/lib';
use ClassOwnName::Caller;

is call-make(), 1, 'Style.new in a method of class Style builds that class';
is call-own-name(), 'Style', 'the class names itself';
is own-style(), 7, 'the caller\'s own Style is still its import';
is call-line-width(), 4, 'a bare Line in class Style::Line is the class Line';
