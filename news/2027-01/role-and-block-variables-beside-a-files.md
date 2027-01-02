# A role's and a block's variables beside the file's of the same name

- A class whose role's body declares `my $n` stored into the role's `$n` when its
  own methods edited the `$n` of the file around it. Each now has its own
  variable, in a module and in a program.
- An edit of an array or a hash that a block declares (`{ my Int %h = …;
  %h<k>:delete }`, `{ my @a = 7, 8; @a.pop; … }` at the end of a routine) changed
  the module's variable of that name.
- `my Int @a` in a routine of a module gave its type to the file's `@a`: a later
  `@a.push("x")` died.
- A routine of a file without a package read `Nil` for the file's `our` variable
  when a routine of the program imported the file and assigned the variable.
- In a module file without a package, the methods of a class with `our @v`, `our
  %v` or `our $v` used the file's `my` of that name. A `my Int @v` in a role's
  body no longer types the file's or the class's `@v`, an `EVAL` in a role's
  method uses the role's variables.
- A routine's own `my $v`, handed to an `is rw` parameter or assigned in a list
  (`($v, my $q) = 8, 9`), changed the module's `$v` too, from the second call on.

The same holds for a role that uses a variable from outside it while the class
that does the role declares one of that name: the role's methods write the
outer variable, no longer the class's (#26157). And a block, `gather` or `start`
in a method means the class's `our` variable, also when the file has a `my` of
the name:

```raku
my @v = 1, 2;
class C {
    our @v = 50, 51;
    method m { (gather { @v[0] = 9; take 1 }).eager }
}
C.m;
say @C::v; # [9 51]
say @v;    # [1 2]
```
