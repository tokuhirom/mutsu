# Report the argument error after an undeclared routine

With no declaration of `f`, Rakudo reads `f // 3` as a call with an
empty regex and `f < 3` as a call with an unfinished word list. mutsu
now reports those errors, finds the second term in `f & 3`, and skips
embedded comments before a misplaced operator (#24380).
