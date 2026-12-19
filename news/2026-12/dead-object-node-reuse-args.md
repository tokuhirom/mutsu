# Constructors with arguments also reuse dead objects' memory

The node reuse of #22859 (ADR-22816) only served constructions that copy the
class's slot template as is (`nqp::create`, a bare `Class.new`). A
constructor with arguments, which builds the attributes first, now moves them
into a kept node of the same layout too. A `Q.new(a => $i, b => 'x')` loop
went from about 210 to 200 ns per object (rakudo: about 345 ns).
