use Test;

# In a file with a `constant`, code of a routine reads the sigilless variable of
# the scope it is written in, not one of the block that calls it (#24655).

plan 9;

constant c = 1;
my \v = 1;
my \text = "t{c}";
sub plain { v }
sub nested { sub inner { v }; inner() }
class K { method z { v }; method s { text } }
sub local-class { my class L { has $.x = v; method z { v } }; L }
multi candidate(Int) { v }

{
    my \v = 2;
    my \text = 'u';
    is plain(), 1, 'in a sub';
    is nested(), 1, 'in a nested sub';
    is K.z, 1, 'in a method';
    is K.s, 't1', 'a string';
    is local-class().z, 1, "in a method of a sub's class";
    is local-class().new.x, 1, 'in the default of its attribute';
    is candidate(1), 1, 'in a multi candidate';
    is v, 2, 'the block has its own';
}

throws-like { v = 3 }, X::Assignment::RO, 'it is not writable';
