# Cheaper blocks that call a method of a class, as in `cas $!head, -> $next { Node.new(...) }`

A block or closure whose body names a class and calls one of its methods is
called without a full frame now. The class was taken for a variable around the
block.
