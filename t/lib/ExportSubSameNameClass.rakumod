# A class named like the module, whose body declares a `sub` with the same
# name as the unit's exported `sub` (IConv's shape).
class ExportSubSameNameClass is export {
    sub conv(Int $a, Int $b) { "inner $a $b" }
    method go() { conv(1, 2) }
}

sub conv(Str $s, :$to!) is export { "outer $s $to, " ~ ExportSubSameNameClass.go }
