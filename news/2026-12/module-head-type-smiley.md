# A type smiley on a module's published head names the module's type

After `use Getopt::Advance::Option`, the bare `Option` names the module's
role through the compound-name head its `class Option::Boolean` publishes
(#20505), but `Option:D` built a definite type object from the bare
spelling: `(Option:D).^name` was `Option:D` instead of
`Getopt::Advance::Option::Option:D`, so Test's `does-ok $opt, Option:D`
could not match it from its own scope (84 failures in Getopt::Advance's
t/03-types). A smiley's base now resolves like the bare name does (#20544).
