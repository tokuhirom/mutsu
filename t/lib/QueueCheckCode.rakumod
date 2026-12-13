# Fixture for t/modules/import-export/role-body-once-with-export-check-code.t
# (#21526): a module whose `sub EXPORT` queues check code on the importing unit.
sub EXPORT(|) {
    $*CU.add-check-code({ $*ERR.print: '' });
    %()
}
