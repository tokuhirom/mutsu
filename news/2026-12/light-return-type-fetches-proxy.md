# A light call's return check reads a returned Proxy's FETCH

`sub p($x --> Int) { Proxy.new(...) }` died with "Type check failed for return
value; expected Int but got Proxy" from its second call on, when the call took
the positional-light path. That path checked the declared type against the
Proxy itself. It now FETCHes a returned Proxy once before the check, as the
full call path does (#20782): a natural completion hands the fetched value
back, and an explicit `return` keeps the Proxy for the caller, as rakudo does
(#22236).
