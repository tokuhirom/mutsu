# EVAL snapshots only the classes that have methods

Each `EVAL` unit saved the user method rows of every class in the registry,
built-in ones included, so it could restore a class the unit removed. Most of
those classes have no user methods, and saving them meant interning each name
and building an empty row list per class per `EVAL`. The snapshot now walks
only the classes that have rows. A class left out had no rows, so restoring it
to none is unchanged.
