# A `sub EXPORT` binding an operator under another, computed operator name: the
# importer parses it at the routine's own `.prec`
# (t/oo/trait/prec-trait-refused-on-non-operator.t, #21405).
sub EXPORT {
    my sub infix:<op>($a, $b) is equiv(&infix:<~>) { "$a|$b" }
    Map.new: ('&infix:<' ~ 'z' ~ 'z>' => &infix:<op>)
}
