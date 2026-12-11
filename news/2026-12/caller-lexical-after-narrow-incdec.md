Caller-frame readers such as the string form of `throws-like` see the
updated lexical after `++` or `--`, including when the module cache was
populated by a program that reads caller frames. (#20995)
