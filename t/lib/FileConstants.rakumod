constant $file-constant = 9;
sub bump($v is rw) { $v = 7 }
sub refused(&c) { (try { c(); 1 }) // 'refused' }
sub file-tries is export {
    (
        refused({ $file-constant = 3 }),
        refused({ $file-constant++ }),
        refused({ my $n := $file-constant; $n = 3 }),
        refused({ bump($file-constant) }),
    )
}
sub file-constant is export { $file-constant }
