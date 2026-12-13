my constant T = &infix:<*>;
sub infix:<qq>($a, $b) is tighter(T) is export { $a ~ $b }
