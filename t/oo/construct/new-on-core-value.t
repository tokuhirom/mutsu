use Test;

# `.new` on a value is `.new` of its class.

plan 7;

is-deeply (1, 2).Seq.new((3, 4).iterator).List, (3, 4), 'a Seq with an iterator';
is 'a b'.words.new.^name, 'Seq', 'a Seq without one';
is-deeply (1, 2).Slip.new(3).List, (3,), 'a Slip';
my $whatever = *;
isa-ok $whatever.new, Whatever, 'a Whatever';
throws-like { my $regex = /a/; $regex.new }, X::Cannot::New, 'a Regex has none';
throws-like { my &code = sub { }; &code.new }, X::Cannot::New, 'neither has a Sub';
is-deeply [1, 2].new(3), [3], 'an Array, as before';
