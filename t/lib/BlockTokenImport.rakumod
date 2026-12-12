# Fixture for t/grammar/use-block-token-import-lexical.t (#21409).
unit module BlockTokenImport;
my token DIGS is export { \d+ }
my regex WORD is export(:w) { \w+ }
