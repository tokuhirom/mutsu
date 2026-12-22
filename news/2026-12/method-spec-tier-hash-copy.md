# Hot methods run `my %h = <hash>` without leaving specialized code

A specialized method body stopped at `my %h = self.some-hash` whenever the
call returned a hash, and handed the rest of the method to the general frame.
It now copies the hash itself.
