# An `augment`ed method writes the variables of the scope that declared it

`augment class Str { method bump() { $n++ } }` incremented a copy: the
file-scope `my $n` stayed 0, though the same method in an ordinary class
worked (#19795). A class method's body is compiled together with the class,
and the compiler tells the declaring scope which of its variables the body
writes, so that scope keeps them in shared cells. An `augment` body is only
stored, and each method is compiled at its first call without seeing the
declaring scope. Nothing reported the write, so `$n` stayed a plain local,
and the method's assignment landed in its own frame.

The `augment` declaration now compiles each of its methods once, for
analysis, and passes on their captures exactly as a class declaration does.
The declaring frame also keeps its variables mirrored into the env, so the
augmented method reads their current values too.
