# The next method of a chain gets the caller's variables

`callsame` and `nextsame` in a method, `.+f` and `.*f`, and hyper method calls
handed the next method the values of the arguments. A method that writes to its
argument died, although the call named a variable (#25897):

```raku
class F { method f(\h) { h = 8 } }
class G is F { method f(|c) { callsame } }
my $n = 1;
G.f($n);
say $n;              # 8

class C { method up(\h) { h++ } }
(C, C)».up($n);
say $n;              # 10
```

They hand on the variable itself now: a scalar, an element, `$_`, a dynamic
variable or an attribute.

A `**@a` parameter had the opposite problem. When a Capture brought the caller's
variable, `@a[0]++` changed that variable. Its elements are its own now.
