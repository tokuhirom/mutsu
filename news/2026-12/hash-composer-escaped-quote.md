Hash composer lookahead now skips escaped quotes in single quoted strings,
so apparent topic or placeholder references inside those strings cannot
change a hash into a block. This fixes Algorithm::AhoCorasick's locate test.
