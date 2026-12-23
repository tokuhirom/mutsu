# The parser no longer scans every core operator name after each term

Telling a core infix glued to its left operand (`1× 2`) from an undeclared postfix walked the whole table of core infix
names after every term, with a Unicode lookup for each name that is not ASCII. A string `EVAL` of `3+4+5+6+7+8+9` took
3.6 times the instructions it took before. The parser now classifies the first character once and looks only at the
names that start with it.
