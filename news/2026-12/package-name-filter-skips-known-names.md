# Package name lookups no longer re-copy every known name after a write

Each `package -> name` table (package variables, routines, and the like)
keeps a filter of every name it holds, so a lookup of a name no package has
skips the walk over the package chain. A write to a package's map marks that
whole map for re-indexing, and the next lookup copied every key of each
marked map into the filter again, allocating a string for each even when the
filter already had it. Loading a module tree marks hundreds of maps that
share most of their names: a warm `use Gnome::Gtk3::ApplicationWindow`
re-copied 7.9 million keys, of which 6,466 were new.

The filter now probes each key and allocates only a name it lacks. That
warm load went from 16.82G to 15.65G instructions (-6.9%) on a release build.
