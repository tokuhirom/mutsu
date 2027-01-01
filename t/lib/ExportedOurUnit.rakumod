unit module ExportedOurUnit;
our $value is export;
our @list is export;
our %h is export;
sub put-value($v) is export { $value = $v }
sub get-value is export { $value }
sub st($v) is export { @list = $v.comb }
sub sh is export { @list }
sub sth($v) is export { %h = $v => 1 }
sub shh is export { %h }
