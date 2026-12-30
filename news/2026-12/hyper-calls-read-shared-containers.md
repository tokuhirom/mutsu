# Hyper method calls and destructurings read shared containers under their lock

- `my ($x, $y) = @a`, `@a>>.method` and `@a>>.&code`, also over nested arrays
  and hashes, read the container without the lock that keeps other threads from
  restructuring it (ADR-0068). With another thread pushing or shifting, the
  program died with "range start index 21 out of range for slice of length 0"
  or crashed with a segmentation fault. They read from a copy made under the
  lock now.
- A hyper call of a method that changes nothing (`@a>>.WHICH`) no longer puts
  back the elements it had read when another thread has changed the array since.
