# `&?ROUTINE` in a multi is the running candidate

In a `multi` sub or method `&?ROUTINE` is the candidate whose body runs, with
its own signature, and calling it does not dispatch to a sibling. It used to be
the dispatcher. In a private method it is that method, and the `.dispatcher` of
a multi method's candidate is the dispatcher of its class (#23890).
