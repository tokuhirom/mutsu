# `Regex.Bool` is a method row

ADR-21132 slice 1 (G4). `$re.Bool` and `$re.so` were answered by a by-name test in both VM
method-call ops (`try_regex_bool_method`), ahead of the method table, because the oracle
snapshot had no `Regex` owner. The snapshot now lists `Regex` (regenerated from rakudo
2026.11), and `Regex.Bool` is an `Interp` row over `Interpreter::regex_bool`, the routine every
boolification site already shares. `.so` and `.not` reach it through `Mu`'s rows, which ask the
receiver's `Bool`. The two VM intercepts are gone, and `Regex.^find_method("Bool")` and a
computed `."$name"()` call now find the method, which used to die with "No such method".
Part of #11276.
