# Loop kernel hash helpers borrow the hash

The loop kernel's hash element helpers (`%h{$k}++`, `%h{$k} = $v`, reads)
cloned the hash node out of its slot on every call, moving its atomic
reference count up and back down. They now borrow it when the slot holds the
hash itself: the rakupp suite's `hash` kernel drops from 45.2M to 43.2M
instructions.
