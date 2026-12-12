# A slice index holding variables reaches a user object's `AT-POS`

`$o[($p,)]` on a user `Positional` answered a "Type DS does not support
associative indexing" Failure: each slice element was classified by its own
view, and one still in its variable's container fell to the `AT-KEY` arm.
Elements are now classified by the value they hold. Dan's `DataFrame.series`
builds that slice inside a `gather`, so `.dtypes` reported every column as
`Nil`; together with the multi-dim fix (#21477) Dan's `t/04-upd.t` now passes
(#21478).
