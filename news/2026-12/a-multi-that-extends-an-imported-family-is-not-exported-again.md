# A multi that extends an imported family is not exported again

A module that imports an exported `proto` and adds a `multi` to it without `is export` used to export
the family as its own. A program that used only that module got candidates it never asked for, and a
`multi` of the program with the same name died with "Cannot find" or lost candidates.

As in Rakudo, the added candidate now belongs to the family of the `proto`: the module itself calls
it, and so does a program that imports the `proto` from the module that exports it, in whichever order
the two modules are loaded. The extending module exports nothing (#25909).

The same holds for a family whose module declares no `proto`, or an `our proto`.
