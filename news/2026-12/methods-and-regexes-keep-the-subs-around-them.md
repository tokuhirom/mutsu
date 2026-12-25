### Methods and regexes keep calling the subs of the scope around them

A method, an attribute or parameter default, a grammar rule and the code of a
regex now call the `my sub` of the block or routine they were written in after
that scope has ended (#23954). They used to look the name up again when they
ran, and found nothing or an outer sub of the same name:

```raku
my sub v { 'outer' }
sub f { my sub v { 'inner' }; my class C { method m { v() } }; C }
say f().m;                                   # inner
sub g { my sub v { 'inner' }; rx/ a { say v() } / }
'a' ~~ g;                                    # inner
```

A `sub` in the body of a class declared in a block or an `EVAL` also stays
callable for the methods of that class.
