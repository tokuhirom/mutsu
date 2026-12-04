unit module FileDisplayFixture;

# Rakudo spells this compilation unit's file with the name it was loaded
# under: `"/abs/t/lib/FileDisplayFixture.rakumod (FileDisplayFixture)"`.
sub display-file() is export { $?FILE }
sub display-frame-file() is export { callframe(0).file }
sub display-dies() is export { die "from the fixture" }
sub display-evals(Str $code) is export { EVAL $code }
