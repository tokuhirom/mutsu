# An EVAL no longer copies the program's routine names

Each string `EVAL` copied every routine name of the program into a set, and turned each one into
a string to look for a newly declared `MAIN`. It now asks the routine table saved before the call
instead, and skips the `MAIN` scan entirely when the call declared no routine (#22586).
