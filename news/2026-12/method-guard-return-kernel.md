# A method's leading `return if ...` answers without a frame

A method whose body starts with guards such as

```raku
method !normalize-comparator(Mu $a, Mu $b --> Nil) {
    return if $!priority-test.defined;
    ...
}
```

now has its leading guards run as a method kernel. When a guard returns, the call ends there
without a method frame. When none returns, the kernel has only read values, and the frame runs
the whole body as before. A code object is now a kernel value too, so `$!code.defined` and the
truth of a code attribute are answered in the kernel. This covers methods with no return spec
and methods declared `--> Nil`.

LeftistHeap's `!normalize-comparator` call drops from about 25,900 to 16,000 instructions, and
the Grid-graph application benchmark (40×40) runs 4.1% fewer instructions. Part of #18267.
