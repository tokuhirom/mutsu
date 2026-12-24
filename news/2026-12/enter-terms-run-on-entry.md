# An `ENTER` written as a term runs when its scope is entered

`{ say 1; my $x = ENTER { say 2; 3 } }` prints 2 before 1, and the `ENTER`
terms and statements of a block run in the order they are written.
`my $y; ENTER { $y = 5 }; say $y` in the main program prints 5: the
declaration no longer resets what the phaser stored. An `exit` in such a term
ends the program without its `END` phasers.
`my $x := ENTER { my $q = 5; $q }` binds the container the block returned, so
`$x = 9` works.
