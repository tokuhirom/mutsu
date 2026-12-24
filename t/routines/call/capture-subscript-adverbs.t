use Test;

# The adverbs of a subscript on a Capture, and a store into one that is not in a
# variable.

plan 27;

my $c = \(1, 2, :a(3), :foo);
is-deeply $c<a>:exists, True, 'a named argument it has';
is-deeply $c<b>:exists, False, 'one it has not';
is-deeply $c<b>:!exists, True, 'negated';
is-deeply $c[1]:exists, True, 'a positional it has';
is-deeply $c[2]:exists, False, 'one it has not';
is-deeply $c[*-1]:exists, True, 'an index from the end';
is $c[0, 5]:exists, (True, False), 'a slice of positionals';
is $c<a b>:exists, (True, False), 'a slice of names';
is-deeply \(:foo)<foo>:exists, True, 'a Capture that is not in a variable';
is-deeply [].Capture<foo>:exists, False, 'an empty one';
is $c<a>:exists:kv, ('a', True), ':exists with :kv';

is $c<a>:kv, ('a', 3), ':kv by name';
is ($c<a>:p).raku, ':a(3)', ':p by name';
is $c<a>:k, 'a', ':k by name';
is $c<a>:v, 3, ':v by name';
is $c[1]:kv, (1, 2), ':kv by index';
is ($c[0]:p).raku, '0 => 1', ':p by index';

throws-like { $c<a>:delete }, Exception, ':delete by name', message => 'Can not remove values from a Capture';
throws-like { $c[0]:delete }, Exception, ':delete by index', message => 'Can not remove elements from a Capture';
is $c.raku, '\(1, 2, :a(3), :foo)', 'the Capture is as it was';

throws-like { \(1)[0] = 2 }, X::Assignment::RO, 'a store into a literal argument';
throws-like { \(:a(1))<a> = 2 }, X::Assignment::RO, 'or a named one';
my $x = 1;
\($x)[0] = 2;
is $x, 2, 'a store into a variable that was captured';
\(:$x)<x> = 3;
is $x, 3, 'by name';

is pair(1, 2).raku, '1 => 2', 'pair() keeps an Int key';
is pair('a', 2).raku, ':a(2)', 'and a Str one';
is pair(1.5, 2).key.^name, 'Rat', 'and a Rat one';
