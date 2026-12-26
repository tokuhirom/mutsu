# An endless range among the indices of a slice assignment

`@a[0, 2..*] = 7, 8, 9` died with "Index out of bounds", and one level down
(`%h<k>[0, 3..*] = 7, 8, 9`) it stored a `Nil`. The range now names the elements
up to the end of the array, also through an accessor.
