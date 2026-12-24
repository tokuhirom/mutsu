use Test;

# The `$_` of a block is what the block is called with (#23643): a variable or
# an element, which it can write, or a value, which it cannot.

plan 19;

my $refused = 'Cannot assign to an immutable value';

my $x = 1;
is-deeply ($x ~~ { $_ = 5 }), True, 'a block that writes its topic matches';
is $x, 5, 'and writes the variable matched';
is-deeply ($x ~~ { $_ = 0 }), False, 'its value decides';
is-deeply ($x !~~ { $_ = 7 }), False, 'also negated';
is $x, 7, 'which writes as well';

my $text = 'ab';
$text ~~ { s/a/b/ };
is $text, 'bb', 'a substitution in the block';
$text ~~ { tr/b/c/ };
is $text, 'cc', 'a transliteration in the block';

my @a = 1, 2;
@a[0] ~~ { $_ = 5 };
is-deeply @a, [5, 2], 'an element is written';

given $x {
    when { $_ = 4; False } { flunk 'no match' }
    when { $_++ } { pass '`when` calls its block' }
}
is $x, 5, '... with the variable of the `given`';

throws-like { 5 ~~ { $_ = 5 } }, Exception, message => $refused, 'a literal is refused';

my $y = 1;
my &write = { $_ = 7; $_ };
throws-like { write($y + 0) }, Exception, message => $refused, 'the value of an operator';
throws-like { write($y.abs) }, Exception, message => $refused, 'the value of a method';
throws-like { write(@a.elems) }, Exception, message => $refused, 'a count';
throws-like { write("$y") }, Exception, message => $refused, 'a string';
is write($y), 7, 'a variable is written';
is $y, 7, '... in place';
write(@a[1]);
is-deeply @a, [5, 7], 'so is an element';
is-deeply (2 ~~ { $_ == 1 }), False, 'a block that only reads matches as before';
