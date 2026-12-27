# A name after a block that hides it is the outer variable again

`my $v = 1; EVAL '{ my $v = 2 }; $v'` gave `Nil`: after the block the name still
stood for the block's variable. So did a constant or a sigilless variable of a class
body, both in the statement after the block and in the class's methods. They now
mean the declaration around the block, as in Rakudo.
