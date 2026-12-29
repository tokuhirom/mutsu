# Junction arguments thread when a closure calls a sub of its block

A closure calls a sub declared in its enclosing block through the captured code
object, and that path did not autothread:

```raku
{
    sub p(Int $c) { $c + 1 }
    my &a = { p(any(1, 2)) };
    say a();   # any(2, 3); died with "expected Int but got Junction"
}
```

It now threads like a direct call of the sub (#25398). The loop over the values
of a junction, of which the frame-lexical and the lexical-import calls had a
copy each, is now one function, `thread_over_junction`.
