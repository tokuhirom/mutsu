use Test;

# `++«` and `--«` step elements that sit in containers of their own.

plan 7;

my $n = [[4, [5, 6]],];
$n»++;
++«$n;
is-deeply $n, $[[6, [7, 8]],], '++« after »++ on nested arrays';
my $inner = $n[0];
--«$n;
is-deeply $n, $[[5, [6, 7]],], '--« steps them back';
is-deeply $inner, $[5, [6, 7]], 'the nested array is stepped where it is stored';

my $c = 1;
my @a;
@a[0] := $c;
++«@a;
is $c, 2, 'a bound element steps its variable';
$c = 9;
is-deeply @a, [9], '... and stays bound to it';

my %h;
%h<a> := $c;
++«%h;
is $c, 10, 'a bound hash value steps its variable';
$c = 3;
is-deeply %h, %(a => 3), '... and stays bound to it';
