# A kept lexical class re-enters without flushing every method cache

A `my class` declared in a routine is kept across entries of that routine
(#16978, #18070), but every entry still rewrote each method's captured
environment. That rewrite bumped `Registry::method_generation`, which empties
every method, multi-dispatch and call-plan cache in the program, so the next
method call on the class re-resolved from scratch.

Following ADR-17639 D1, the methods of such a class now hold their capture in
a per-method site cell (`runtime::SiteCaptureCell`). Every clone of the
definition, including each cached resolution, shares the cell, so a re-entry
writes the new frame into it and changes no definition. Methods still read the
most recent entry's frame, as in rakudo.

Measured with callgrind on a release build, 2,000 calls of the #17639 repro:
the shape with a body statement (`my $y = 1`) went from 283.4M to 224.7M
instructions (-21%), and the purely declarative shape from 187.9M to 129.2M
(-31%). The issue's goal (within 3x of rakudo) needs ADR-17639 D2 as well.
