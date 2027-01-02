# A file without a package: the class's `our` variables, its role's `my`
# variables and the file's have the same names.
my @v = 1, 2;
my %v = k => 1;
my $v = 1;

role Inner {
    my @v = 30, 31;
    my %v = k => 30;
    my $v = 30;
    method role-edit { @v.push(5); %v<z> = 5; $v++ }
    method role-set { @v = 6, 7; %v = s => 6; $v = 6 }
    method role-eval { EVAL Q｢@v.push(8); %v<e> = 8; $v += 8｣ }
    method role-state { "{@v}|{%v.sort.map({ .key ~ .value })}|$v" }
}
role Loose { method loose-edit { @v.push(9); $v += 9 } }

class WithOur does Inner is export {
    our @v = 50, 51;
    our %v = k => 50;
    our $v = 50;
    method class-edit { @v.push(5); %v<z> = 5; $v++ }
    method class-set { @v[0] = 6; %v<s> = 6; $v = 6 }
    method class-eval { EVAL Q｢@v.push(8); %v<e> = 8; $v += 8｣ }
    method class-state { "{@v}|{%v.sort.map({ .key ~ .value })}|$v" }
}
class WithMy does Inner does Loose is export {
    my @v = 70, 71;
    my %v = k => 70;
    my $v = 70;
    method class-edit { @v.push(5); %v<z> = 5; $v++ }
    method class-set { @v = 6, 7; %v = s => 6; $v = 6 }
    method class-eval { EVAL Q｢@v.push(8); %v<e> = 8; $v += 8｣ }
    method class-state { "{@v}|{%v.sort.map({ .key ~ .value })}|$v" }
}
sub file-names is export { "{@v}|{%v.sort.map({ .key ~ .value })}|$v" }

# A role's typed variables give no type to the others of their names.
my @t = 1, 2;
role Typed { my Int @t = 3, 4; method typed-role { @t.push(5); ~@t } }
class Untyped does Typed is export {
    our @t = 7, 8;
    method typed-class { @t.push("c"); ~@t }
}
sub typed-file is export { @t.push("f"); ~@t }

# A routine's own scalar beside the file's.
sub set66($p is rw) { $p = 66 }
sub rw-argument is export { my $v = 50; set66($v); $v }
sub rw-argument-in-block is export { { my $v = 50; set66($v); $v } }
sub listed-store is export { { my $v = 50; ($v, my $q) = 8, 9; $v } }
sub block-store is export { do { my $v = 50; $v++; $v } }
