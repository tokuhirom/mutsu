# An `our sub` of a block that never ran has the block's variables

```raku
my $x = "program";
package P {
    my $c = { my $x = "block"; our sub f { $x = "changed"; $x } };
}
say P::f();   # changed
say $x;       # program, was changed
```

`P::f` can be called although the block around it never ran. It read and
changed a variable of the same name further out, here the program's. Now it has
the variables of the block, empty until the block runs, and the subs of one
block share them. The same mix-up in the block of a `.map`, when the sub wrote
through a closure, is fixed too (#25850).

One `our sub` in a block anywhere in the program also made other subs change
the variable of their caller instead of their own (`sub g { $x ~~ s/a/c/ }`
called from a sub with a parameter `$x`). They now change their own.
