# Subs that build a typed `CArray` from a list run compiled

A sub that turns a list into a `CArray` for a native call

```raku
sub words(Positional:D $word --> CArray[Str]) {
    my $result = CArray[Str].new;
    for $word.list.kv -> $i, $token { $result[$i] = $token.Str }
    $result[$word.elems] = Str;
    $result
}
```

now runs in a compiled body once it is called often. Its `Positional:D`
parameter, its `CArray[Str]` return type, `CArray[Str].new`, the loop over
`.list.kv` and the element stores each sent it to the interpreter before.

A `for @a.kv` loop that runs while another thread shrinks `@a` no longer dies
with an internal error: the loop read the Array's length outside its lock.
