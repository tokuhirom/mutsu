use Test;

# `[...]` on a type object (#23190): a bare value is a list of one item, a
# container that holds a type object has no element yet.

sub type-of-int { Int }
class HasInt { has Int $.x }

is-deeply HasInt.new.x[0], Int, 'the result of an accessor';
is-deeply type-of-int()[0], Int, 'the result of a sub';
is-deeply (Str)[0], Str, 'a parenthesized type';
is-deeply (Int, Str)[1][0], Str, 'an item of a list';
fails-like { type-of-int()[1] }, X::OutOfRange, 'a value has one item';
fails-like { (Str)[1] }, X::OutOfRange, 'a parenthesized type too';

my $t = Int;
is-deeply $t[0], Any, 'a variable';
is-deeply $t[1], Any, 'a variable, any index';
is-deeply ($t[0]:p), (), ':p';
is-deeply ($t[0]:kv), (), ':kv';
is-deeply ($t[0]:k), (), ':k';
is-deeply ($t[0]:v), (), ':v';
is-deeply ($t[0]:!p), (0 => Any), ':!p';
is-deeply ($t[0]:!k), 0, ':!k';
is-deeply ($t[0,1]:p), (), ':p on a slice';
is-deeply ($t[0,1]:!kv), (0, Any, 1, Any), ':!kv on a slice';
is-deeply (type-of-int()[0]:p), (), ':p on a value';

throws-like { $t[0;1] }, X::Multi::NoMatch, 'two dimensions';
throws-like { type-of-int()[0;1;2] }, X::Multi::NoMatch, 'three dimensions on a value';

throws-like 'class MyList is List { }; MyList[Int]', X::NotParametric, 'a List subclass';
throws-like 'class MySeq is Seq { }; MySeq[Int]', X::NotParametric, 'a Seq subclass';
lives-ok { EVAL 'class MyArray is Array { }; MyArray[Int]' }, 'an Array subclass';

done-testing;
