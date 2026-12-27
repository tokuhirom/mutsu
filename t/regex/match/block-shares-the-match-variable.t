use Test;

# Before 6.e a block uses the `$/` of the routine around it (#24984 changes
# only 6.e).
"abc" ~~ /(b)/;
if 1 { "xyz" ~~ /(x)/ }
is ~$0, 'x', 'an `if` block sets the `$/` around it';
"abc".match(/(c)/);
is ~$0, 'c', '`.match` sets the caller\'s `$/`';
"abc" ~~ /(b)/;
("ac", "cd")>>.match(/(c)/);
is ~$0, 'b', 'a hyper `.match` does not';

done-testing;
