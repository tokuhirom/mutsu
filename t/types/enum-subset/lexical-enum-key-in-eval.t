use Test;

# The qualified name of a `my enum` value names it in an `EVAL` too.

plan 9;

my enum Color <red green>;
is-deeply EVAL('Color::green'), green, 'a value of the enum of the file';
is EVAL('Color::green.value'), 1, 'its value';
is EVAL('EVAL("Color::red")'), red, 'an EVAL in an EVAL';
is EVAL('given green { when Color::green { 5 } }'), 5, 'as a matcher';
is EVAL('do if Color::green { 2 }'), 2, 'as a condition';
is EVAL('sub f(Color $x) { $x }; f(Color::green)'), green, 'as an argument';

sub inner {
    my enum Size (small => 'S', big => 'B');
    EVAL('Size::big')
}
is inner().value, 'B', 'an enum of a routine';

is EVAL('my enum Color <blue pink>; Color::pink').key, 'pink', 'the one of the EVAL comes first';

throws-like { EVAL 'Color::nope' }, Exception,
    message => "Could not find symbol '&nope' in 'Color'", 'a key it does not have';
