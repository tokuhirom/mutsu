# Multi dispatch sees a role a Hash or Array `does`

After `%h does R`, the variable keeps the plain Hash node, which carries the
role. Multi dispatch ranked and cached that argument as a plain `Hash`, so a
`multi f(R:D \h) is default` lost to `multi f(Associative:D \h)`, and the
dispatch cache handed the first call's winner to later calls. Both now use
the node's composed view (Hash::Util's `lock_value` / `unlock_value`).
