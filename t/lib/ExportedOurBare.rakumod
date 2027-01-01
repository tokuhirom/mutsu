our $field is export;
our @arr is export = 1, 2;
our %ha is export = a => 1;
sub fill($v) is export { $field = $v }
sub rd is export { $field }
sub sta($v) is export { @arr = $v.comb }
sub sha is export { @arr }
