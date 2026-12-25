use Test;

# Values behind a role or a `$` are still what they are.
plan 14;

is sprintf("%d", 5 but "x"), "5", 'sprintf %d of a number with a string mixed in';
is sprintf("%x", 255 but role { }), "ff", '... %x with a role';
is sprintf("%.1f", 1.5 but "a"), "1.5", '... %f';
is (5 but role { }).fmt("%03d"), "005", '.fmt';

my Mu $none = none(42);
ok $none ~~ Mu, 'a junction in a variable is a Mu';
nok $none !~~ Mu, '... and not not one';
my Mu $any = any();
ok $any ~~ Mu, 'an empty any';
nok $none ~~ Any, 'but no Any';

is-deeply (1, $(Int), 2).grep(*.defined).List, (1, 2), '.defined of an itemized type object';
is ($(Int) // 5), 5, '... and //';
ok $(3).defined, 'an itemized number is defined';

throws-like 'my $n = 0xↂ', Exception, 'a letter number is no hexadecimal digit';
throws-like 'my $n = 0x②', Exception, '... nor is another number';
is 0xFF, 255, 'hexadecimal digits are';
