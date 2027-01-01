my class errno { method answer { 42 } }
my class Priv { method answer { 43 } }
sub zero-args is export { UNIT::errno }
sub one-arg($x) is export { UNIT::errno }
sub named(:$x) is export { UNIT::errno }
sub upper is export { UNIT::Priv }
sub upper-one($x) is export { UNIT::Priv }
sub bare is export { errno }
