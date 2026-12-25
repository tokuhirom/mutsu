# A rule's code reads the variables of the body that declares it

The blocks, assertions and interpolations of a `token`, `rule` or `regex` now read the variables and call the routines of the grammar or role that declares the rule (#24106):

```raku
grammar G { my $v = 1; token t { a { say $v } }; token TOP { <t> } }
grammar H is G { my $v = 2 }
H.parse("a");    # 1; was 2
```

Two roles composed into one grammar may use the same variable name as well. A parameter or a `:my` variable of the rule is nearer than the grammar's variable of the same name; the grammar's used to win.

The keys of a role's `my enum` belong to that role: a class can compose two roles whose enums share a key.

A class declared inside a block keeps its variables, subs and enum keys apart from those of its roles too, as a class at the top of a file does:

```raku
{
    role R { my $v = 1; method r { $v } }
    class C does R { my $v = 2; method c { $v } }
    say C.r, C.c;    # 12; was 22
}
```
