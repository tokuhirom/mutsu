unit module ConstantReturnInClass;

# A trait reads the return type of a method, which is a `constant` of the file.
constant small = int8;
our @seen;
multi sub trait_mod:<is>(Method $m, :$noted!) { @seen.push: $m.returns.defined }
class Holder { method answer(--> small) is noted { 3 } }
