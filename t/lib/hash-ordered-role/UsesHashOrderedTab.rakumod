unit module UsesHashOrderedTab;
use	Hash::Ordered;
class Tuple is Hash::Ordered { }
sub tuple-name is export { Tuple.^name }
sub ordered-is-role is export { Hash::Ordered.HOW.^name.contains(q[Role]) }
