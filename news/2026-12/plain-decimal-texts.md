# Reading a decimal number from a string is faster

`"3.976371176641209e1".Numeric` and other plain decimal texts, with an exponent
or up to 38 digits, are read without the general number reader. JSON::Fast reads
every number of a JSON text this way. The other steps it takes for a number and
for an array are shorter too: loading a file of 5000 points runs a fifth fewer
instructions.

Two one-time costs of a program are also smaller: the first `::($name)` that
looks for a package, and the first look into the table of Rakudo's method
signatures.
