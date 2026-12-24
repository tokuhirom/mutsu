unit module ShowExporter;

# An imported routine for a `&show` parameter to hide.
sub show($v) is export { "imported $v" }
