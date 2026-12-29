# `loop (my $i = 0; …; $i++) { … }` runs in compiled bodies

A hot method or sub with a counted C-style loop left its compiled body at the
loop. Such a loop now runs inside it, `next` and `last` included, when its step
is one `++` or `--`. A body that has to stop part-way through an iteration, in
the condition, the body or the step, is continued by the interpreter from there.
