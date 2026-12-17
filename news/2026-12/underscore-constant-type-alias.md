# A constant type alias may start with an underscore

`my constant __syscall_slong_t = int64` (MQ::Posix) was not followed as a type
alias: the alias walk only accepted names starting with a letter, to keep the
topic `_` out. A CStruct member typed with it then started as the `int64` type
object instead of `0`, so `mq_getattr` results read back as `(int64)`. Names
that start with `_` followed by a word character are aliases now; the topic
and the interpreter's `__mutsu_*` keys are still not (#22447).
