# Fixture for t/modules/import-export/eval-export-hook-import-set-from-run.t
# (#13441): the hook names `Opt` under a literal key, but returns it only
# when the `use` passes arguments.
sub EXPORT(*@a) {
    @a ?? %( 'Opt' => Int ) !! %()
}
