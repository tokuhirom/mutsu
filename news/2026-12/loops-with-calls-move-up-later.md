# Loops that call with arguments are optimized later

A hot loop is compiled twice: quickly at first, then once more with the
optimizer. The second time came after 1,000 iterations. For a body that calls
methods or subs with arguments the optimizer earns its cost back only after
some 5,000, because most of the time goes to the callees, so such a loop now
waits that long. A module-style program with a loop of 1,400 such iterations
runs about 4% fewer instructions, over 13% fewer lines of machine code.
