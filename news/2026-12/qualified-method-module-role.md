# A qualified method call names the module's role

In `unit module M; role Opt { method sv($v) { ... } }; class Opt::Str does Opt { method sv($v) { self.Opt::sv($v) } }`,
the qualifier `Opt` names the role `M::Opt`. mutsu compared the qualifier by
its written name against the instance's MRO and roles. So a call made after
`use M` died with "Cannot dispatch to method sv on Opt because it is not
inherited or done by M::Opt::Str". The same declarations in a program worked.
When the written name matches nothing, the qualifier is now also resolved
through the running package before the check (#20509).

Getopt::Advance's option classes call `self.Option::set-value(...)` this way.
