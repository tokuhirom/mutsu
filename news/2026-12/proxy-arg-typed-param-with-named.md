# A Proxy argument binds a typed parameter beside a named one

A routine with a typed positional and a named parameter
(`sub f(Str $in, Bool :$numeric)`) died with "expected Str but got Proxy"
when the argument was a `Proxy`, such as an `is rw` `AT-KEY` result
(`$elem<css>`), once the call took the light binder (a later call, or an
imported routine). That binder now reads the Proxy through, as the general
binder does for a parameter that does not bind the caller's container. This
fixes CSS::Selector::To::XPath's `t/01_xpath.t` (#22876).
