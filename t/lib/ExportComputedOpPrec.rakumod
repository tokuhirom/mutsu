# A `sub EXPORT` binding a routine declared under a plain name to a computed
# operator name: the importer parses the operator at the routine's own `.prec`
# (t/oo/trait/prec-trait-non-operator-routine.t, #21405).
sub EXPORT {
    my sub op($a, $b) is equiv(&infix:<~>) { "$a|$b" }
    Map.new: ('&infix:<' ~ 'z' ~ 'z>' => &op)
}
