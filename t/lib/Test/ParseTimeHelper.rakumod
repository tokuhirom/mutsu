# A `Test::`-namespaced helper module exporting a plain routine, like roast's
# Test::Util.
unit module Test::ParseTimeHelper;

sub helper-greeting() is export { 'hello from the helper' }
