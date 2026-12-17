# A warm load registers an `is native` routine at its first use

ADR-21203 amendment A2.3 (ADR-18012 S2b). A precompiled module's warm load now
defers the registration of each `is native` declaration listed in its BEGIN
log, trait included, until the routine's name is first looked up, as it
already did for plain routines. The declaration's signature type aliases
(`Pointer`, an imported type term) are resolved when it is deferred and carried
to the registration, so a signature that names one no longer forces eager
registration.

A module whose routines a program imports directly gains the trait time it
never calls. MagickWand and Gnome::Gtk3 import their native modules from other
modules or declare them in class bodies; the next slices of the amendment cover
those.
