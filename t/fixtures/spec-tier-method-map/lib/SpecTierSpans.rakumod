unit module SpecTierSpans;

# Called by its qualified name with named arguments from a compiled method of
# another compilation unit.
our sub spans(@a, @b, Bool:D :$mid = False, :$by = 1 --> Map:D) {
    helper();
    %(min => @a, length => @b.map(* * $by).Array, jacobian => 2e0)
}
sub helper() { 1 }
