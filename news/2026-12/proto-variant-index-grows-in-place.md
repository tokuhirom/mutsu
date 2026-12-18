# Grammar proto variants are indexed incrementally

Creating a grammar mixin type (`G but SomeRole`) registers the role's tokens, and every token
registration starts a new token-definition generation. The index of proto variants
(`token foo:sym<…>`) used to be rebuilt from every registered key on the first lookup in each new
generation, about 13M instructions per rebuild once a program has a few thousand token keys.
The index is now updated by the keys that were added, removed or redeclared since the last
lookup, each filed in its sorted place. Armenian-number-parsing, which builds one mixin type per
language, rebuilt the index 19 times; the part of the run that creates those types went from 1.24G
to 1.03G instructions.
