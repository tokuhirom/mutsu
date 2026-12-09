# IterationBuffer's methods need no name gate in the VM

Both method opcodes carried a twelve-name list that forced an
`IterationBuffer` past the native method entry. The carried-state check just
before it already does the same for every row `IterationBuffer` declares, so
the list could never fire and is gone (ADR-11276 §9.252). Behaviour is
unchanged.
