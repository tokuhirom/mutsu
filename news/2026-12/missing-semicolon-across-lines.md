# A missing `;` between two lines is an error whatever the next line says

```raku
say 5
say 6;
```

dies with "Two terms in a row across lines (missing semicolon or comma?)", as
in Rakudo. mutsu reported it only when the second line opened with a variable
or a literal, and ran both statements otherwise.
