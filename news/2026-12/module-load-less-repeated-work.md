# Loading an installed distribution repeats less work

A program that uses an installed distribution loads its modules one after
another. Each load read the distribution's JSON metadata and parsed it twice:
once to choose among the installed distributions that provide the module, even
when there was only one, and once more to build `$?DISTRIBUTION`. A lone
candidate is now taken without parsing its metadata, and the metadata parsed
for one module is kept for the next module of the same distribution.

Declaring a class also got cheaper. For each method the declared parameters
were compared with the compiled ones by rendering both as text, and the
method's syntax tree was copied twice. They are now compared directly, and the
tree is copied once.

Two more costs of declaring a class are gone. A forward declaration
(`class C { ... }`) no longer compiles the methods an early registration of
the full class left under its name; the full declaration brings its own. And
the class's table entry is written again only after a declaration that can
change it, not after every method and source line.
