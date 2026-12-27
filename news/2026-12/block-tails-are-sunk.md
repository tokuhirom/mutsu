# The last value of a gather, supply, whenever or given block is sunk

The last statement of a block whose value nobody takes is now sunk like every
other statement. In a `gather`, `supply` or `whenever`, in a `given`, `with`,
`when` or `default` used as a statement, and in a `CATCH`, that value was
dropped, so a lazy `Seq` never ran, a `Failure` went unnoticed and a user's
`sink` method was not called:

```raku
sub walk($n) { return if $n > 3; take $n; (2 * $n, 2 * $n + 1).map: { walk $_ } }
say gather { walk 1 };    # (1 2 3); it was (1)
```
