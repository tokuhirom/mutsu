unit module ImportedProtoKept::Other;
our proto sub ipk($a, $b) is export {*}
multi sub ipk($a, $b) { "other" }
