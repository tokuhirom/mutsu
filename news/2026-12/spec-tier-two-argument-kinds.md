# Compiled bodies for a second set of argument types

A sub, closure or method whose code is compiled for the argument types of its
first calls gets a second compiled body when it is called with other types.
Those calls ran interpreted before, as calls with a third set of types still
do. `1D-integrals` of the Raku application benchmarks runs 1% fewer
instructions.
