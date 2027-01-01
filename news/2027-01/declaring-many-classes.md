# Declaring many classes takes time proportional to their number

Each class declaration compared its name with that of every type known so far,
and each `EVAL` copied and walked the tables of all classes, so a program with
hundreds of classes, or one that declares classes in many `EVAL`s, slowed down
with the square of their number (#25836).
