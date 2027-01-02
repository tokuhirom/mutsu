my @v = 1, 2;
my $v = 3;
my %v = a => 1;
class AssignedOurs is export {
    our @v = 50, 51;
    our $v = 7;
    our %v = z => 1;
    method read { "@v[] $v %v.keys()" }
    method store { @v = 8, 9; $v = 8; %v = y => 2 }
}
sub after-the-body is export { @AssignedOurs::v.raku }
sub of-the-file is export { "@v[] $v %v.keys()" }
