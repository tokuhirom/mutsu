# A `[ ]` operator for one type no longer slows stores into plain arrays

A module that declares `multi sub postcircumfix:<[ ]>` for its own class (Math::SparseMatrix, Pretty::Table) used to turn off
the short path of every `@a[$i] = $v` in the program. The store now asks whether any candidate's first parameter takes a
plain array, as element reads already did, and stays on the short path when none does.
