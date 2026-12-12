# Calls through `proto method m(|) {*}` run about four times faster

A method declared as `proto method m(|) {*}` plus `multi` candidates used
to cost about 5.9 µs per call, against 1.3 µs for the same candidates with
the implicit proto. Every call ran the proto body. That body resolved the
winner, then ran it on a fresh copy of its method definition, so the
definition's lazily built memos (interned names, binder shapes, the frame
plan) were rebuilt on every call. The arguments' types were checked again on
top of that.

Such a proto has a `{*}`-only body and a lone capture signature, so it binds
nothing and changes nothing about the call. When no class above the proto's
owner declares a candidate of the name, the proto's candidate-set boundary
excludes nothing too. The call now takes the ordinary multi dispatch and its
call-site plan, at 1.4 µs. A proto that does bind or narrow anything still
runs as before. That path now runs the cached winner itself instead of a
copy, and it looks the proto up once per class and method instead of four
times per call.

`ML::TriesWithFrequencies`, whose `merge` is such a proto, builds a
10,000-word trie in 7.5 s instead of 8.7 s (#21074).
