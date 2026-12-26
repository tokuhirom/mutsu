use v6;
use Test;

# #24491: a string matcher is a string, also when it spells the name of an
# enum type.

plan 3;

enum Colour <red green>;
is-deeply <Order x>.grep("Order").List, ("Order",), 'the name of a core enum';
is-deeply ("Colour", red).grep("Colour").List, ("Colour",), 'the name of a declared enum';
is-deeply ("Colour", red).grep(Colour).List, (red,), 'the type itself still matches its values';
