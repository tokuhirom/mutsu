# Nested subs run as specialized bodies

A `my sub` that reads a variable of the routine around it could not be
specialized: its body ran one interpreted op at a time. Such a body now reads
the outer variable directly, calls its sibling subs, pushes to outer arrays,
stores into outer hashes, and calls `substr` and `index` without leaving the
specialized form. A `while` whose condition calls a sub is specialized too.

In an HTML tokenizer made of nested subs, a remembered search went from 3.4 to
1.7 microseconds, and a push of a new token from 5.4 to 1.4. The whole
tokenizer is about 15% faster on a large page (#24087).
