# `my multi` in a routine body no longer registers its candidates on every call

A routine that declares `my multi` candidates in its body used to register and
rank them again each time it was entered, which cost about 25 µs per call. The
family is now registered once and its ranked candidates are kept with the
routine, so an entry costs about as much as one `my sub`. Two routines declared
in the same block may also use the same name for their own families; the call
used to be reported as ambiguous.
