# A loop body's `my $x := %h<k>` runs as one compiled step

In compiled loop bodies, a `my $x := %h<k>` or `my $x := @a[i]` statement with
a local aggregate and a literal key now runs its subscript and seats the
element's cell in one step, skipping the declaration's general bookkeeping
when the target is reached by name nowhere else. 100k iterations of
`my $t := %h<a>` went from about 103 ms to 34 ms (#17874).
