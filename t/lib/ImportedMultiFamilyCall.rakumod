# Fixture for t/routines/imported-multi-family-bareword-call.t: an exported
# `my proto` with candidates that differ by arity, a required named argument
# and a slurpy, as Array::Sorted::Util's `inserts` does.
my class NotFound is Int { }

my proto sub ins(|) is export {*}
my multi sub ins(\h, $n, NotFound :$pos!) { "pos-two" }
my multi sub ins(\h, $n, :&cmp = &[cmp], :$force) { $force ?? "force-two" !! "two" }
my multi sub ins(\h, $n, **@also, NotFound :$pos!) { "pos-also" }
my multi sub ins(\h, $n, **@also, :&cmp = &[cmp], :$force) {
    "also({@also.elems})" ~ ($force ?? "!" !! "") ~ (&cmp(1, 2) eqv Less ?? "<" !! "?")
}

my proto sub kind(|) is export {*}
my multi sub kind(Int $x) { "Int" }
my multi sub kind(Str $x) { "Str" }
my multi sub kind($x) { "Any" }

my proto sub step(|) is export {*}
my multi sub step(Int $x) { "Int:" ~ callsame() }
my multi sub step(Cool $x) { "Cool" }

my proto sub nat(|) is export {*}
my multi sub nat(array[int] $a, Int:D $n, :$force) { "int" ~ ($force ?? "!" !! "") }
my multi sub nat(array[str] $a, Str:D $n, :$force) { "str" ~ ($force ?? "!" !! "") }
my multi sub nat(\h, $n, :$force) { "any" ~ ($force ?? "!" !! "") }

sub not-found() is export { NotFound.new(3) }
