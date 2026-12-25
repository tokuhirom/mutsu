use Test;

# `($x = "a") ~~ s///` changes what the assignment stored into (#23733).

plan 13;

$_ = 'q';
($_ = 'x y') ~~ s/x/z/;
is $_, 'z y', 'an assignment to the topic';
$_ = 'x';
($_ ~= 'x y') ~~ s:g/x/z/;
is $_, 'zz y', 'an operator assignment to it';
($_ = 'ab') ~~ tr/a/b/;
is $_, 'bb', 'with tr///';

my $s;
($s = 'x y') ~~ s/x/z/;
is $s, 'z y', 'a variable';
($s //= 'no') ~~ s/z/x/;
is $s, 'x y', 'which //= leaves alone';
ok (($s = 'xx') ~~ s/x/y/), 'the match answers what it found';
nok (($s = 'xx') ~~ s/q/y/), 'or that it found nothing';
is $s, 'xx', 'and changes nothing then';

my @a = 'xx';
(@a[0] = 'xy') ~~ s/x/z/;
is-deeply @a, ['zy'], 'an array element';
my %h;
(%h<k> = 'xy') ~~ s/x/z/;
is-deeply %h, %(k => 'zy'), 'a hash element';
my $i = 1;
(@a[$i] = 'xy') ~~ s/x/z/;
is-deeply @a, ['zy', 'zy'], 'an element named by a variable';

my Int $n;
throws-like { ($n = 12) ~~ s/1/3/ }, X::TypeCheck::Assignment, 'the text is not an Int';

my $p;
my $q;
($p = $q = 'xx') ~~ s/x/y/;
is "$p $q", 'yx xx', 'only the outer one of two assignments';
