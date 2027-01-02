# The `our` variables of a file without a package, beside a class that has
# variables of the names and does a role that means the file's.
our @v = 1, 2;
our %v = a => 1;
role MeansTheFile { method seen { "@v[] %v.keys.sort()" } }
class HasItsOwn does MeansTheFile {
    my @v = 50, 51;
    my %v = b => 50;
    @v = 60, 61;
    method store { @v = 7, 8; %v = c => 7; "@v[] %v.keys()" }
}
sub read is export { "@v[] %v.keys.sort()" }
sub add is export { @v.push(7); %v<z> = 1 }
