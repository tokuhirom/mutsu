use Test;

# Uni.new takes its codepoints as `*@codes` does.
plan 10;

my @c = 0x44, 0x307, 0x323;
is Uni.new(@c).codes, 3, 'an array';
is Uni.new(|@c, |@c).codes, 6, 'a slip';
is Uni.new(@c xx 10).codes, 30, 'a list of arrays';
is Uni.new(flat @c xx 10).codes, 30, 'a flattened list of arrays';
is Uni.new(((0x44, 0x307), (0x323,))).codes, 3, 'nested lists';
is Uni.new(65..67, 70).Str, 'ABCF', 'a range among others';
is Uni.new((65..67, 70)).Str, 'ABCF', 'a range in a list';

throws-like { Uni.new($(0x44, 0x307)) }, Exception, 'an itemized list is one argument',
    message => /'cannot unbox to a native integer' .* 'List'/;
throws-like { Uni.new([(0x44, 0x307), 0x323]) }, Exception, 'and so is an element of an array',
    message => /'cannot unbox to a native integer'/;
throws-like { Uni.new(1..Inf) }, X::Cannot::Lazy, 'an endless range is refused';
