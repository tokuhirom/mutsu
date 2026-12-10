# A role's `multi submethod BUILD` is dispatched, not run candidate by candidate

The construction phases ran each role-provided `BUILD`/`TWEAK` candidate as
its own step. For a role declaring `multi submethod BUILD`, every candidate
ran in turn, so the first one whose attributive parameter could not take the
argument died with a type-check failure:

```raku
role M {
    has A $.address;
    multi submethod BUILD(A:D :$!address) { }
    multi submethod BUILD(Str:D :$address) { $!address = A.new(v => $address) }
}
class C does M { }
C.new(address => 'x');   # Type check failed in binding to parameter '$!address'
```

The candidates of one role's multi submethod now form a single step. Each
construction dispatches among them as any multi-method call does. When no
candidate binds, the error is `X::Multi::NoMatch` listing the role's
signatures, as on rakudo.

With this fix and the block-final `}` parse fix, Email::Address's
`t/mailbox.t` (REA-only sweep, #20342) matches rakudo.
