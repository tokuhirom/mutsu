# Assigning through a `handles`-forwarded rw method writes

`$obj.header($k) = $v`, where `header` is forwarded with
`handles <header>` to an object whose `header` is `is rw` and returns a
Proxy, did nothing (#21760). The method-lvalue path looked only at the
forwarder, which has no body and is not `rw`, so it read the assignment as
the setter call `$obj.header($v)`.

It now asks the delegate's method whether it returns a container, and then
assigns through what the forwarded call returns. Smack's
`Smack::Client::Response.from-wapi` sets every header this way, so its
middleware tests saw no headers at all.
