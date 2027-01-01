# A multi-dimensional store locks the rows on its way

`@c[0][3; 1] = $x` in one thread beside `@c[0][3; 1]` in another could read a
freed value, crash, or find no element at all: the store locked the variable's
container, the read the row it had been handed. The store now holds the rows it
goes through as well, as a chained store (`@c[0][3][1] = $x`) does (#26104).
