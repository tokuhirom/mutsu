unit module ExportTagConstant;

# The tags an `is export(...)` trait names, spelled once as a constant of
# colon pairs (FindBin writes its `OPTION-TAGS` this way).
constant OPTION-TAGS = |( :resolve, :verbose );

sub probe() is export( :Probe, :DEFAULT, OPTION-TAGS ) { 42 }
sub hidden() is export( :Hidden ) { 7 }
