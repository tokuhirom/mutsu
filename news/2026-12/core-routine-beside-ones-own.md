# `&CORE::head` is the built-in routine

`&CORE::head` and `CORE::<&head>` ran the program's own `sub head`, and
`&CORE::skip` the `skip` of `Test`. For every routine of the setting they now
answer the built-in one, and nothing for a name only the program has (#25065).
