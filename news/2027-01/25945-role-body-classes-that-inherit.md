# Classes of a role body that inherit from each other stay related

`my class E is D` in the body of `role R[::T]` inherited from the `D` of an
earlier composition once the role was composed a second time. It inherits from
the class that `D` names (#25945).
