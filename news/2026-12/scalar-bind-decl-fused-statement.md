# A loop body's `my $x := $y` runs as one compiled step

In compiled loop bodies, the eight ops of a `my $x := $y` statement between two
plain scalars (neither reached by name) now run as one step that seats the
shared container in both slots. 100k iterations went from about 46 ms to 14 ms
(#17874).

A loop body that binds a hash or array element (`my $t := %h<a>`) is now
compiled too; it ran interpreted before.
