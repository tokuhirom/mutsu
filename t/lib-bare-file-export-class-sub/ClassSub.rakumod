# A bare-file module whose class is named like the module, and whose class
# body declares a lexical sub of the same name as an exported top-level sub
# (the shape of IConv: `class IConv { sub iconv(5 args) is native }` beside
# `sub iconv(buf8 $buf, ...) is export`).
class ClassSub is export {
    sub convert($a, $b, $c) { "inner $a $b $c" }
    method run($x) { convert($x, 2, 3) }
    method CALL-ME($x) { convert($x, 'c', 'm') }
    sub helper($a, $b) { "inner helper" }
    method use-inner-helper { helper(1, 2) }
}

# A file-scope helper of the same name as a class-body sub: the module's own
# routines reach the file-scope one.
sub helper($x) { "helper $x" }
sub use-helper is export { helper(1) }

sub convert($x, :$tag = 'outer') is export {
    "$tag " ~ ClassSub.run($x)
}

multi sub pick-one(Int $x) is export { "int $x" }
multi sub pick-one(Str $x) is export { "str $x" }
