unit module UnitClassMultiExtends::Base;
proto sub ucme(|) is export {*}
multi sub ucme(Str $n) { "str $n" }
