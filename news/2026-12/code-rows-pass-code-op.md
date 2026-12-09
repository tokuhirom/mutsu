# Routine and Code rows pass the selected operation

`Routine`'s and `Code`'s built-in method rows (`wrap`, `unwrap`,
`is-wrapped`, `candidates`, `dispatchees`, `add_dispatchee`, `rw`,
`assuming`, `cando`, `set_name`, `yada` and a regex value's routine answers)
now pass a `CodeOp` to the body for the receiver's kind instead of the method
name, so the `Sub`, method-object and regex bodies no longer compare the name
again (ADR-11276 §9.219). Behaviour is unchanged.
