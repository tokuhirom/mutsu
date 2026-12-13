unit module ETCUnit;
my constant T = &infix:<*>;
sub infix:<pp>($a, $b) is tighter(T) is export { $a ~ $b }
my constant L = &infix:<+>;
sub infix:<ll>($a, $b) is looser(L) is export { $a ~ $b }
