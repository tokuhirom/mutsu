# Plain number literals are read in one pass

A literal of plain digits (`45`) or plain digits with an exponent (`45e0`, `7E-2`) is now read
in a single scan before the other literal forms are tried. Before, the parser first tried it as
a decimal fraction, built and dropped an error, and then copied its digits into a string to read
it as an integer. Radix, underscore, fraction and imaginary forms are unchanged. This saves about
2% of a Brute-force-style `EVAL` (#22586) and speeds up the parse of every program with
number literals.
