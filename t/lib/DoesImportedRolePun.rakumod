# A role with an array attribute, punned by its importer after a class of
# the importer does it (Getopt::Advance's ContextProcessor, #20512).
unit module DoesImportedRolePun;

role CP is export {
    has @.contexts;
    method kinds() { @!contexts.map(*.^name).join(',') }
}
