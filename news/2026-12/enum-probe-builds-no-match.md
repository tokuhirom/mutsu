# Method calls on captures no longer build the whole `Match`

The fast path for `.value`, `.key`, `.Int` and `.Str` on enum members asked
every receiver whether it is an enum member in a way that built the complete
attributes of a lazy `Match`. It now looks at the value's tag only. A loop that
reads captures allocates about a sixth less, back to what it was before that
path was added (#25777).
