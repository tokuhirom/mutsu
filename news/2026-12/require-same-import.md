# `require` of a file that uses the program's modules

When a block or routine loaded a file with `require` and that file used a module
the program had imported too, such as Test, the program's own imports of it
were gone afterwards ("Unknown function: done-testing"). They stay (#24344).
