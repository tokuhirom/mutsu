unit module SubscriptGateMat;
class Mat is export { has @.v }
multi sub postcircumfix:<[ ]>(Mat:D $m, $i) is export { 'mat:' ~ $m.v[$i] }
our sub module-read(@a, $i) is export { @a[$i] }
