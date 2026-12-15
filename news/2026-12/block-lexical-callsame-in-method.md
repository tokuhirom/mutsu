# A block's `my &callsame` shadows the re-dispatcher in a method

A `my &callsame` (or `&callwith`, `&nextsame`, ...) declared in a block now
shadows the re-dispatcher inside a method of a class declared in that block,
as in rakudo. The method's captured binding is a shared cell, and the check
for a lexical re-dispatcher took the cell for a non-callable, so the call
re-dispatched to the parent's method (#22307).
