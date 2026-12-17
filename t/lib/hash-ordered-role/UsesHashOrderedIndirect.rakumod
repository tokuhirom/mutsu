unit module UsesHashOrderedIndirect;
use UsesHashOrdered;
sub indirect-is-role is export { Hash::Ordered.HOW.^name.contains(q[Role]) }
