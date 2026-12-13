# A closure keeps a block's `my token`

A `my token` or `my rule` declared in a block is now that block's `&name`
binding for the closures created in it, as a block's `sub` already was
(#21762). Before, the closure looked the token up by name when it ran, and
the block's exit had already removed it, so the match quietly failed:

```raku
my &c;
{ my token t { ^ "  " }; &c = -> $l { so $l ~~ &t } }
say c("  x");   # True (was False)
```

A `whenever` body in a `supply` block that matched against the block's token
(TAP::Harness's parser does this) failed the same way.
