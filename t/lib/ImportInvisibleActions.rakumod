grammar ImportInvisibleGrammar { token TOP { \w+ } }

# Its `make` is the core one: the module imports no other.
class ImportInvisibleActions { method TOP($/) { make ~$/ ~ '!' } }

sub import-invisible-parse(Str $s) is export {
    ImportInvisibleGrammar.parse($s, actions => ImportInvisibleActions.new).made
}

# A routine only the importer imported, looked up by the module's code.
sub import-invisible-lookup() is export { EVAL 'imported-only()' }
