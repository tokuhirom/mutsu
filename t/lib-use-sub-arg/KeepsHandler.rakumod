# Fixture for t/modules/import-export/use-sub-arg-is-the-installed-routine.t
# (ADR-19959 slice 1): `sub EXPORT` keeps the routine a `use` passes it and
# calls it while the importer is still being parsed.
my $kept;
my $at-export;

sub EXPORT(*@args) {
    $kept = @args[0];
    $at-export = $kept(20);
    Map.new(
        '&kept-handler'    => sub { $kept },
        '&value-at-export' => sub { $at-export },
    )
}
