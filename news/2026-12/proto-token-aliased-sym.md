# `<alias=.sym>` in a proto-token candidate

`<option=.sym>` calls a proto-token candidate's `sym` under another name.
mutsu only rewrote `<sym>` and `<.sym>` into the candidate's literal symbol, so
the aliased form was left as a method call: with one candidate it died with
"No such method 'sym'", and with several it lost to a sibling. It now captures
the symbol as `$<option>`, so Net::Telnet's whole suite passes, as on rakudo
(#20763).
