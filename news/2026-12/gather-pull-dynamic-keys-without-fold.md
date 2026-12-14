# A gather pull finds the captured dynamics without folding the capture

Each pull of a lazy `gather` copies the dynamic variables (`$*x`) that are visible where the consumer runs into the puller (`Env::tier_dynamic_entries`). For a closure's capture fallback, it found those keys by folding every layer of the capture into one merged tier first, which copied each captured entry, system names too, only to read off the few `$*` keys. On Math::Sequences' `@A000793` (Landau's function, a recursive nested `gather`) that fold and dropping the merged tiers was about 14% of all instructions (#19680).

The capture view now answers the dynamic keys from each layer's cached key list, skipping the names a layer hides, so no merged tier is built for this.
