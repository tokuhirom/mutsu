# `.^lookup` finds an inherited attribute accessor

`Child.^lookup('name')` returned nothing when `has $.name` was declared on a
parent class; only the class's own accessors were found. The MRO walk now
finds the accessor at its declaring class, and an accessor or method nearer
in the MRO wins over one further up.
