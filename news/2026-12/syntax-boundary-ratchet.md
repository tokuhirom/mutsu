# A ratchet on the parser's future crate boundary

`scripts/check-layer-deps.py` (run by `make check-layer-deps` and CI) now guards a second
boundary for ADR-21905, which moves the tokenizer, the parser and the RakuAST frontend into their
own crate (`mutsu-syntax`) so external tools such as cccc (#20734) can link the parser without the
interpreter. The modules that move are listed in the script; every `crate::` path from one of
them to a module that stays (`value`, `runtime`, `env`, `gc`, `opcode`, ...) is counted per file
in `scripts/syntax-boundary-baseline.txt`. It starts at 935 references in 416 files (786 of them
to `value`), may only go down, and the crate is cut out when it reaches zero.
