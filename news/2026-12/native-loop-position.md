# Native array loop topics follow their position

After a shift, splice or unshift inside a loop over a native array, the
topic reads and writes the value now at its index. For example,
`my int @a = 1, 2, 3; for @a { @a.shift if $_ == 1; print $_ }` prints
`23`. A closure that captures the topic keeps that same position (#23277).
