use Test;

# A compound assignment through a call whose callee is an expression writes
# through the container an `is raw` routine returns (#20494).

plan 9;

my $t = 'x';
my &e = sub () is raw { $t };
my $c = &e;

$c() ~= 'a';
is $t, 'xa', 'a scalar holding the routine';
(&e)() ~= 'b';
is $t, 'xab', 'a parenthesized code variable';
&e() ~= 'c';
is $t, 'xabc', 'a code variable called directly';

my $n = 5;
my &num = sub () is raw { $n };
(&num)() += 2;
is $n, 7, 'an arithmetic compound assignment';

my $u;
my &undef = sub () is raw { $u };
(&undef)() //= 'set';
is $u, 'set', 'a short-circuit operator assigns when it has to';
(&undef)() //= 'again';
is $u, 'set', 'and leaves a defined value alone';

my $calls = 0;
sub pick() { $calls++; &e }
pick()() ~= 'd';
is $t, 'xabcd', 'a callee expression...';
is $calls, 1, '...is evaluated once';

my $s = 'p';
(sub () is raw { $s })() ~= 'q';
is $s, 'pq', 'an anonymous routine called on the spot';
