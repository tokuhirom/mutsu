# An object's table of undeclared attributes is allocated on demand

Every object carried an empty hash table for the attributes its class layout
does not declare, which nearly none ever uses: four words in each object's
node, an out-of-line clone when the class's slot template was copied, and an
out-of-line drop when the object died. The table is now one word, null until
the first such attribute is stored (#22816).

An `nqp::create` loop went from about 1,285 to 1,150 instructions per object
(about 90 to 82 ns), a bare `Class.new` loop from about 2,760 to 2,690.
