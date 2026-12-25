# The feed operators have rakudo's precedence

`==>` and `<==` are looser than every other infix. `my $x = 5, 6 ==> f()`,
`return 1, 2 ==> f()`, `take 1, 2 ==> f()`, `[+] 1, 2 ==> f()`,
`@a[0, 1 ==> f()]` and `:a(1, 2 ==> f())` feed the whole list, where mutsu fed
only its last item. A fed pair is a positional argument, `{ a => 1 ==> f() }`
is a block, and a sink that is no routine call or variable is refused at
compile time (#23908).

`my $x will leave { ... } = 5, 6` runs its trait, and `... = 5 and f()` no
longer panics.
