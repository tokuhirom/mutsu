unit module SameNamedFamily::ProtoOnly;

proto sub fampx(|) is export {*}
multi sub fampx(Int:D $a) { "mod $a" }
sub call-fampx($a) is export { fampx($a) }
sub fampx-family is export { &fampx }
