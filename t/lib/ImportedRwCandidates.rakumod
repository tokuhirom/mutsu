unit module ImportedRwCandidates;

proto sub irw-tag(|) is export {*}
multi sub irw-tag(Int:D $n)       { "Int $n" }
multi sub irw-tag(Str:D $s is rw) { $s ~= '!'; "rw $s" }
multi sub irw-tag(Str:D $s)       { "ro $s" }

multi sub irw-add(Int:D $a, Int:D $b) is export       { $a + $b }
multi sub irw-add(Str:D $s is rw, Int:D $b) is export { $s ~= $b; $s }

multi sub irw-arity(Int:D $a is rw) is export  { $a++; 'one' }
multi sub irw-arity(Int:D $a, Int:D $b) is export { 'two' }

multi sub irw-next(Int:D $n where * > 5) is export { 'big ' ~ callsame }
multi sub irw-next(Int:D $n) is export             { "int $n" }
multi sub irw-next(Str:D $s is rw) is export       { 'rw' }

subset IrwEven of Int where * %% 2;
multi sub irw-sub(IrwEven $n is rw) is export { $n += 2; "even $n" }
multi sub irw-sub(Int $n) is export           { "any $n" }
