# A CHECK phaser of a module sees the types the module declares after it
# (#21909): a method's value-form CHECK that the method's parameter makes the
# prologue lift, and a top-level CHECK.
class Early is export {
    method later($s) { (CHECK ::(q[Later])).new }
    method later-sub($s) { my $z = $s; (CHECK ::(q[LaterRole])) }
}
our $top-check-saw;
CHECK { $top-check-saw = ::(q[Later]).^name }
sub top-check-saw is export { $top-check-saw }
class Later is export { method hi { "later" } }
role LaterRole is export { }
