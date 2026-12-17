# A short `~` result is stored inline: one allocation instead of two

A `Str` built by `~` used to be a body (`Arc<StrBody>`) holding a separate `String` buffer: two
allocations, and two frees when it was dropped. `StrBody` already had an inline form for short
slices (up to 30 bytes in the body itself). Now a concatenation whose result is at most 30 bytes
of ASCII builds that form directly. This covers a method kernel's `$!v ~ "x"` and the generic
`~` of a shared left operand.

Per iteration (callgrind slope, profiling build):

| loop body | before | after |
| --- | ---: | ---: |
| `$t = $o.m()` with `method m { $!v ~ "x" }` | 2,680 | 2,531 |
| `$t = $a ~ $b` | 2,187 | 2,075 |

ASCII text is NFC and does not compose across a seam, so the result is the text the buffer path
gives. A non-ASCII or longer result takes the buffer path as before. An append to an inline
string (`~=`, the in-place `~`, a loop kernel's append run) turns it into a flat buffer first.
