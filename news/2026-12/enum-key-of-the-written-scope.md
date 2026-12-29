# An enum key means the enum of the scope it is written in

A bare enum key in a routine was looked up in the scope that called it. When
the caller had an enum with a key of the same name, the routine took that one:

```raku
enum Mode <slow fast>;
sub mode(Mode :$m = slow) { $m }
{
    my enum Speed <quick slow>;
    say mode();     # slow; it died, expecting Mode but getting Speed
}
```

The key now names the enum it is written beside: in a body, in the default of a
parameter or an attribute, in `when slow`, in a `where` clause, as a literal
parameter (`sub f(slow)`), in `EVAL 'slow'` and `::('slow')`, and in the code of
a regex.

A type named in the code of a regex, a type a small routine returns
(`sub f { K }`) and the type of a `K $x is copy` parameter had the same fault
when the caller declared its own `my class K`; they are right now, too.
