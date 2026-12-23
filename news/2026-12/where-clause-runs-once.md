# A `where` clause runs once per call

The dispatch of a multi method asks less of a call it has already answered.

- A `where` clause runs once per call. The constructor's native path, the
  dispatch and the binder each ran the clause of a named parameter
  (`multi method new(:@rules! where @rules.all ~~ Pair:D)`), so one `.new` ran
  it up to three times, side effects included.
- The winner of a multi method with a named alias (`:d(:$directed)`) is
  remembered by argument type like that of any other candidate set.
- An argument of a method call is checked for binding the caller's container
  only when some method of that name declares such a parameter.
