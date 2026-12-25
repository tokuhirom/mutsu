# A hash of an enclosing scope is filled as fast as a local one

`{ %h = @l.map({ $_[0] => $_ }) }` with an outer `%h` compiles to a store by
name, and that store did not tell the `.map` that its Pairs are copied and
dropped. The callback ran the general loop, with its topic read by name. The
hint now comes from one place for the stores by name
(`hint_stack_top_seq_copied`), as it does for a store to a local slot (#23857).

The general `.map` loop over an array also made a new handle on the array for
every element, to know which element `$_` is (#23935), and each one was offered
to the cycle collector. It keeps the handle and updates the index
(`TopicState::set_topic_element`).

For ten fills of a 3,000 element hash, the offers to the cycle collector went
from 507,554 to 150,554.

Refs #23857.
