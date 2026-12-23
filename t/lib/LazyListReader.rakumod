unit module LazyListReader;

# Reads the list here, so a lazy callback of the caller runs from this module.
sub read-joined($l) is export { $l.join(',') }
