# A block's variable no longer changes whether an outer one is read-only

After a block that declares its own `my $x := 3`, a routine could no longer assign to the outer `$x` ("Cannot assign to an immutable value"). And after a block with its own `my $x`, a read-only parameter `$x` could be assigned to. Both now behave as in rakudo.
