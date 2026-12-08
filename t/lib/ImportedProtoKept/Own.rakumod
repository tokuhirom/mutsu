unit module ImportedProtoKept::Own;
use ImportedProtoKept::Loader;
proto sub ipk(|) is export {*}
multi sub ipk(|) { "own" }
