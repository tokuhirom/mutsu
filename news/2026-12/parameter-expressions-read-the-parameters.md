# A default or `where` that names another parameter reads that parameter

In a module, a parameter default or `where` clause that names an earlier
parameter read the module's own variable instead when the two had the same name:

```raku
unit module M;
my $limit = 100;
sub f(:$limit = 4, :$max = $limit * 2) is export { $max }   # f() gave 200, now 8
```

The same happened to methods, and to the inner name of a renamed parameter
(`:l(:$limit)`). The parameter is the nearer variable and is now read in all
of these forms.
