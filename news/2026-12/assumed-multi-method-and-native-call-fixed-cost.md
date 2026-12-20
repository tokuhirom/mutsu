# A multi method called through its `.^lookup` object runs the plain call's plan

`self.^lookup('m').assuming(self)` is how `Math::DistanceFunctionish` hands
out its distance functions, and `ML::Clustering::KMeans` calls the result once
per point and cluster center. For a multi method that object is the dispatcher,
which carries no single declaration, so every call re-resolved the owner-bound
name `Class::m` and ran the winner through the general method entry: about
54k instructions against ~2k for `$obj.m(...)`. When the dispatcher's owner is
the receiver's own class, `Class::m` resolves the same candidates as the plain
call, so the call now replays the plain call's method-call plan. A dispatcher
called on an instance of another class (a subclass) keeps the owner-bound path,
which dispatches among the owner's candidates only.

A native call through ADR-22471's intrinsic also stopped resolving its
callsite twice and rebuilding the argument list: `nqp::nativecall`'s body is
now a function the intrinsic enters with the callsite it already looked up.
A direct call of an `is native` routine went from ~43k to ~36k instructions.
