# A role's own token beats the same-named token of a role it does

When a role `Lang does Base` was composed into a grammar or mixed into one, `Base`'s body ran
after `Lang`'s and registered its rules under the same composer, so `Base`'s `token x` replaced
`Lang`'s (and a grammar's own `token x` too). `grammar G does Lang {}; G.parse('l')` failed where
rakudo succeeds. A parent role's plain rule is now not registered over a rule the composer
already holds, so the nearer role's rule stays, as in rakudo (#22773).

ADR-22738's stage 1 (registering such rules once, under the role) was measured and stopped at
-5.5% on the Armenian proxy, short of its -8% stop rule; the ADR records why.
