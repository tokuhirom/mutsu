# `%a{*; "x"} = …` on an object hash, and copies of one

```raku
my %a{Any} = 1 => { x => 1 }, 2 => { x => 3 };
%a{*; "x"} = 7, 8;      # writes the two entries; it added entries named "Int|1", "Int|2"

sub f(%h is copy) { %h.keys[0].^name }
f(%a);                  # Str, was Int: the copy is a plain Hash
```
