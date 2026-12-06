Punning a role without role arguments now binds empty Capture, positional
slurpy and named slurpy parameters. This lets Acme::Cow6 pass its role's
default capture through to the constructor without introducing an argument.
