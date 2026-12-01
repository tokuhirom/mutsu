# A sigilless parameter's read-only check reads its cell in place

A sigilless parameter (`sub jsonify(\obj)`) bound on the light call path to a
container cell -- a hash value, an array element, a `$_` topic -- asks the
cell's binding chain whether the variable is a read-only binding
(`my $x := 5`), once when the call is admitted and once when it binds. The
walk cloned the argument and, under each cell's lock, the cell's content, only
to read the cell's decision, an atomic of the cell itself.

The kind-only walk (`binding_chain_readonly_kind`) now reads each decision in
place and copies a cell's content only when that content is the next cell of
the chain. A one-cell binding, the usual shape, is walked without a single
clone. JSON::Fast's encoder makes such a call for every value it writes
(`jsonify(.value)` over a hash's pairs).
