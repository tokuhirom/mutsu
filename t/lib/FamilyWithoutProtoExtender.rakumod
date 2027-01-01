unit module FamilyWithoutProtoExtender;
use FamilyWithoutProto;
multi plain-fam(Int $x) { "extender $x" }
our sub plain-via($x) is export { plain-fam($x) }
