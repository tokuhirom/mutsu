# An imported multi with an `is rw` candidate remembers its other winners

One `is rw` candidate kept the whole imported family from remembering which
candidate a call runs, so every call ranked the family again, about ten times
the cost. Calls whose argument types rule the `is rw` candidates out are now
remembered.
