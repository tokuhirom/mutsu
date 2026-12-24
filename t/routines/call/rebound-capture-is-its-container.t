use Test;

# https://github.com/tokuhirom/mutsu/issues/23397
# A variable a closure bound to another one is that container, however the
# two are handed to `=:=`.

plan 7;

sub same(\a, \b) { a =:= b }
sub raw(Mu $a is raw, Mu $b is raw, $op) { $op($a, $b) }

my $x = 1;
my $y = 2;
my $z = 2;
my &bind = { $x := $y };
bind;
ok $x =:= $y, 'by name';
ok same($x, $y), 'sigilless parameters';
nok same($x, $z), '... of another container';
ok raw($x, $y, &infix:<=:=>), 'an operator object';
nok raw($x, $z, &infix:<=:=>), '... of another container';
my \alias = $x;
ok alias =:= $y, 'a sigilless alias';
cmp-ok $x, '=:=', $y, 'cmp-ok';
