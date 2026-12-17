# A warm load defers the `sub`s of a unit's class bodies

ADR-21203 amendment A2.2. A precompiled module's `unit class` (or a class at
its top level) now registers its plain `sub`s, and its listed `is native`
ones, at the first lookup of each name, as the module's own top-level `sub`s
already did. The class's methods, `Pkg::<&name>`, `::('&name')` and `EVAL`
see each routine as before. A binding that declares its native routines in
class bodies, as Gnome::Gtk3 does, no longer applies every `is native` trait
at load time.
