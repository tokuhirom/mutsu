# The VM's method-call entries drop their copies of existing rows

`Pair.freeze`, `Deprecation.report` and `Mu.return` are answered by their
method rows on every call path; the by-name copies at the head of the VM's
method-call entries are gone (ADR-11276 §9.221). `return` joins the
methods a junction answers itself, so `any(1, 2).return` returns the junction
on every path, as in Rakudo.
