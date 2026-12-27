use v6.e.PREVIEW;
use Test;

# 6.e knows the boundaries `<|w>` and `<|c>`, and refuses any other name.

plan 8;

for '<|b>', '<|foo>', '<!|b>', '<?|b>' -> $boundary {
    throws-like "'ab' ~~ / a $boundary b /", X::Syntax::Regex::UnrecognizedBoundary, $boundary;
}
throws-like 'my regex r { <|g> }', X::Syntax::Regex::UnrecognizedBoundary, 'in a declaration';
ok  'ab' ~~ / a <?|c> b /, '<?|c>';
nok 'ab' ~~ / a <!|c> b /, '<!|c>';
ok  'ab' ~~ / a <!|w> b /, '<!|w>';
