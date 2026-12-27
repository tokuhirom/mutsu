# `flat` hands on the container of an element that holds an array

`$_ = 5 for flat @a[0], @a[1]` with an array in `@a[0]` assigns the element.
It died with "Cannot assign to an immutable value".
