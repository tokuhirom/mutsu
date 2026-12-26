# A class or role declared in a routine reads the variables of its own scope

A class, role or sub declared in a sub, method or closure no longer reads the
variable of the same name of the block that calls the routine (#24623):

```raku
my $b = 7;
sub f { my class K { method z { $b } }; K }
{ my $b = 8; say f().z }    # 7, was 8
```
