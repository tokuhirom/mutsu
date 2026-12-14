# uniname-words loads fast again on a warm cache

A precompiled module's value-position `BEGIN` is recorded and replayed again
when its body ends in a bare variable or loops over native parameters
(ADR-18012 S1). Those bodies had started to compile with ops the replay-safety
scan did not list (`WrapVarRef`, `CaptureVarCell`, `Dup`), so every warm load
re-ran the body: uniname-words' `t/01-basic` took ~9 s again. It takes ~0.9 s
now (rakudo ~1.5 s).
