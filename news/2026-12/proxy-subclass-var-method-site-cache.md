# The method-site cache answers `.VAR` method calls on a Proxy subclass

A call of a `Proxy` subclass's own method on its `.VAR` object
(`$p.VAR.is-set`, AttrX::Mooish's `AttrProxy` pattern) reached the subclass's
method only after the whole `CallMethod` probe chain had declined the
receiver. The method-site inline cache now classifies such a receiver by its
subclass, as it does an instance by its class: a site that answered one
records the subclass, and its next call with a Proxy of that subclass goes
straight to the subclass's method. The method's own guards (a public
accessor of that name, a wrap chain, a user `^find_method`) are re-checked on
every call.

`$p.VAR.is-set` went from 25.3k to 19.6k instructions per call (release,
callgrind; 29.0k before #22288), which meets #14855's goal of 20k.
