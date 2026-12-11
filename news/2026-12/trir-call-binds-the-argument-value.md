# A TRIR call binds a read-only parameter to its argument's value

`nqp::atpos` on a List's `$!reified` view hands out the element's Scalar, so a TRIR routine can hold a container that it computed. Passed on to another routine, a read-only parameter has to bind that container's value, as the general binder does. The TRIR doors did not all do that (#20991):

- A `CallGen` site's first call goes through the general binder. Later calls take the site's TRIR link (`run_trir_gen_linked`), and the link bound the Scalar itself. The callee's `text.NFD` then met a container and died with `No such method 'NFD' for invocant of type 'Str'`. This happened on the second element and never on the first. That is why the TRIR-admissible rewrite of JSON::Fast's encoder failed only for some hash orders.
- A resolved `CallTr` copied the argument into the callee's slot as it was.
- An inlined callee's `$` parameter slot takes the argument as computed.

The link and the `CallTr` now bind a read-only parameter to the container's value, as the outermost door (`trir_bind_from_stack`) already did. A sigilless parameter that the body does not read at entry binds the container itself, as in Raku, so the link leaves such a call to the generic binder. A `MethodGen` call reads a container receiver through, as the VM's `CallMethod` does. Every method TRIR admits reads only its receiver's value. That covers the inlined callee. `raku` and `gist` still see the container, because they render its itemization.
