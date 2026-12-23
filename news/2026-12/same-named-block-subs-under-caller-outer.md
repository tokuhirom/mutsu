# Same-named subs in sibling blocks keep their own variables

In a program that mentions `CALLER::OUTER::` or a similar chain (roast's
`Test::Util` does), a sub declared in a block could read and write the variables
of another block that declared a sub of the same name. Each such sub now sees
the variables of the block that declares it.

In any program, a sub whose nested block declared another sub of its name wrote
the nested block's variables from then on. It now keeps its own.
