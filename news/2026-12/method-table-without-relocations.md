# The method table needs no work at start-up

The dynamic loader rewrites every pointer in a position-independent executable's tables before `main`
runs, and each page it writes is copied for the process. The table of built-in methods was the largest
one, 225 KB. Its rows now hold indices, and only the function pointers are left for the loader, 33 KB.
The table that turns a name's number back into its text also grows in smaller steps.

`say "hello"` has 800 page faults instead of 879 and uses about 0.3 MB less memory of its own. It takes
0.1 to 0.2 ms less of about 6 ms.
