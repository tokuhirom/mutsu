# Assigning a list to existing variables no longer goes through named temporaries

`($a, $b) = ($b, $a)` and `(@a[0], %h<k>) = f()` kept the right-hand side in
two variables stored and read by name. The values now go from the stack
straight into the targets, or wait in a slot of the frame when a target is an
element.
