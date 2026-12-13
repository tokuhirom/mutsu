unit module CLOpLook;
sub caller-op-eq($a, $b) is export {
    my $m = &CALLER::LEXICAL::("infix:<==>") // &CALLER::LEXICAL::("infix:«==»");
    $m($a, $b)
}
sub caller-op-plus($a, $b) is export { &CALLER::LEXICAL::("infix:<+>")($a, $b) }
