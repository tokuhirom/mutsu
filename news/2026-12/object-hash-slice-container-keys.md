Object-hash slices now use the values in key-array element containers.
A key held in an aliased Scalar selects the same value in a slice as it
does in an individual lookup. (#21085)
