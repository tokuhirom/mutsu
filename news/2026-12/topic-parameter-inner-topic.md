# A `$_` parameter no longer hides the topic of a handler or a loop

In a routine with a parameter `$_`, a `CATCH` or `CONTROL` block saw the argument as its topic instead of the exception, and a bind to the topic of a `for` loop was checked against the parameter's type (#24110):

```raku
sub f(Int $_) { die 'x'; CATCH { default { say .^name } } }
f(1);    # X::AdHoc; was Int

sub g(Int $_) { for 'a' { my $e := $_; say $e } }
g(1);    # a; used to die with a type check
```
