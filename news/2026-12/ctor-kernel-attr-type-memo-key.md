# The construction kernel reads a typed attribute's memo key once per shape

The construction kernel (`Class.new(named...)` and `self.bless(...)` for a
plain class) checked each provided value against its typed attribute on every
construction with `type_matches_value`, whose instance type-check memo key
costs a resolution and a scope read of the type name each time.

A typed attribute's type is fixed by the class shape the kernel is built for,
so the kernel now computes the memo key when it is built and each
construction probes the memo with it. A type the memo refuses (a subset) keeps
the per-call check.

Graph::Grid's a-star search (Grid-graph benchmark, 45x45 minus 30x30 grid),
which builds a `HeapNode` with two typed attributes per heap merge, went from
5.088G to 4.967G instructions, -2.4%.
