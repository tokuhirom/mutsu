# Short substring checks skip the substring searcher

Before running a unit, mutsu checks its code for about twenty names that switch on a prelude
(`Rational`, `IO::Socket`, ...), and each string constant a compile adds is checked for `%_` and
the dispatcher names. Each check built a general substring searcher, whose setup costs more than
scanning a short `EVAL` string. They now scan for the needle's first byte and compare at each
hit. This saves about 2% of a Brute-force-style `EVAL` (#22586).
