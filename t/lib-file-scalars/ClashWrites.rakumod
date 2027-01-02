unit module ClashWrites;
# The program that uses this module has a `$n` of its own.
my $n = 1;
sub now-is is export { $n }
sub back is export { $n = 1 }
sub add-direct is export { $n += 2; $n }
sub add-direct-arg($z) is export { $n += 2; $n }
sub add-bare is export { { $n += 2 }(); $n }
sub add-code is export { my &c = { $n += 2 }; c(); $n }
sub add-code-arg($z) is export { my &c = { $n += 2 }; c(); $n }
sub add-map is export { (1, 2).map({ $n += 2 }).eager; $n }
sub add-map-arg($z) is export { (1, 2).map({ $n += 2 }).eager; $n }
sub add-loop is export { for 1, 2 { $n += 2 }; $n }
sub add-iff is export { if 1 { $n += 2 }; $n }
sub add-inner is export { sub i { $n += 2 }; i(); $n }
sub add-thread is export { (start { $n += 2 }).result; $n }
sub add-gath is export { (gather { $n += 2; take 1 }).eager; $n }
sub add-giv is export { given 3 { $n += 2 }; $n }
sub sub-direct is export { $n -= 1; $n }
sub sub-direct-arg($z) is export { $n -= 1; $n }
sub sub-bare is export { { $n -= 1 }(); $n }
sub sub-code is export { my &c = { $n -= 1 }; c(); $n }
sub sub-code-arg($z) is export { my &c = { $n -= 1 }; c(); $n }
sub sub-map is export { (1, 2).map({ $n -= 1 }).eager; $n }
sub sub-map-arg($z) is export { (1, 2).map({ $n -= 1 }).eager; $n }
sub sub-loop is export { for 1, 2 { $n -= 1 }; $n }
sub sub-iff is export { if 1 { $n -= 1 }; $n }
sub sub-inner is export { sub i { $n -= 1 }; i(); $n }
sub sub-thread is export { (start { $n -= 1 }).result; $n }
sub sub-gath is export { (gather { $n -= 1; take 1 }).eager; $n }
sub sub-giv is export { given 3 { $n -= 1 }; $n }
sub mul-direct is export { $n *= 3; $n }
sub mul-direct-arg($z) is export { $n *= 3; $n }
sub mul-bare is export { { $n *= 3 }(); $n }
sub mul-code is export { my &c = { $n *= 3 }; c(); $n }
sub mul-code-arg($z) is export { my &c = { $n *= 3 }; c(); $n }
sub mul-map is export { (1, 2).map({ $n *= 3 }).eager; $n }
sub mul-map-arg($z) is export { (1, 2).map({ $n *= 3 }).eager; $n }
sub mul-loop is export { for 1, 2 { $n *= 3 }; $n }
sub mul-iff is export { if 1 { $n *= 3 }; $n }
sub mul-inner is export { sub i { $n *= 3 }; i(); $n }
sub mul-thread is export { (start { $n *= 3 }).result; $n }
sub mul-gath is export { (gather { $n *= 3; take 1 }).eager; $n }
sub mul-giv is export { given 3 { $n *= 3 }; $n }
sub inc-direct is export { $n++; $n }
sub inc-direct-arg($z) is export { $n++; $n }
sub inc-bare is export { { $n++ }(); $n }
sub inc-code is export { my &c = { $n++ }; c(); $n }
sub inc-code-arg($z) is export { my &c = { $n++ }; c(); $n }
sub inc-map is export { (1, 2).map({ $n++ }).eager; $n }
sub inc-map-arg($z) is export { (1, 2).map({ $n++ }).eager; $n }
sub inc-loop is export { for 1, 2 { $n++ }; $n }
sub inc-iff is export { if 1 { $n++ }; $n }
sub inc-inner is export { sub i { $n++ }; i(); $n }
sub inc-thread is export { (start { $n++ }).result; $n }
sub inc-gath is export { (gather { $n++; take 1 }).eager; $n }
sub inc-giv is export { given 3 { $n++ }; $n }
sub pre-direct is export { ++$n; $n }
sub pre-direct-arg($z) is export { ++$n; $n }
sub pre-bare is export { { ++$n }(); $n }
sub pre-code is export { my &c = { ++$n }; c(); $n }
sub pre-code-arg($z) is export { my &c = { ++$n }; c(); $n }
sub pre-map is export { (1, 2).map({ ++$n }).eager; $n }
sub pre-map-arg($z) is export { (1, 2).map({ ++$n }).eager; $n }
sub pre-loop is export { for 1, 2 { ++$n }; $n }
sub pre-iff is export { if 1 { ++$n }; $n }
sub pre-inner is export { sub i { ++$n }; i(); $n }
sub pre-thread is export { (start { ++$n }).result; $n }
sub pre-gath is export { (gather { ++$n; take 1 }).eager; $n }
sub pre-giv is export { given 3 { ++$n }; $n }
sub dec-direct is export { $n--; $n }
sub dec-direct-arg($z) is export { $n--; $n }
sub dec-bare is export { { $n-- }(); $n }
sub dec-code is export { my &c = { $n-- }; c(); $n }
sub dec-code-arg($z) is export { my &c = { $n-- }; c(); $n }
sub dec-map is export { (1, 2).map({ $n-- }).eager; $n }
sub dec-map-arg($z) is export { (1, 2).map({ $n-- }).eager; $n }
sub dec-loop is export { for 1, 2 { $n-- }; $n }
sub dec-iff is export { if 1 { $n-- }; $n }
sub dec-inner is export { sub i { $n-- }; i(); $n }
sub dec-thread is export { (start { $n-- }).result; $n }
sub dec-gath is export { (gather { $n--; take 1 }).eager; $n }
sub dec-giv is export { given 3 { $n-- }; $n }
sub set-direct is export { $n = $n + 4; $n }
sub set-direct-arg($z) is export { $n = $n + 4; $n }
sub set-bare is export { { $n = $n + 4 }(); $n }
sub set-code is export { my &c = { $n = $n + 4 }; c(); $n }
sub set-code-arg($z) is export { my &c = { $n = $n + 4 }; c(); $n }
sub set-map is export { (1, 2).map({ $n = $n + 4 }).eager; $n }
sub set-map-arg($z) is export { (1, 2).map({ $n = $n + 4 }).eager; $n }
sub set-loop is export { for 1, 2 { $n = $n + 4 }; $n }
sub set-iff is export { if 1 { $n = $n + 4 }; $n }
sub set-inner is export { sub i { $n = $n + 4 }; i(); $n }
sub set-thread is export { (start { $n = $n + 4 }).result; $n }
sub set-gath is export { (gather { $n = $n + 4; take 1 }).eager; $n }
sub set-giv is export { given 3 { $n = $n + 4 }; $n }
sub max-direct is export { $n max= 9; $n }
sub max-direct-arg($z) is export { $n max= 9; $n }
sub max-bare is export { { $n max= 9 }(); $n }
sub max-code is export { my &c = { $n max= 9 }; c(); $n }
sub max-code-arg($z) is export { my &c = { $n max= 9 }; c(); $n }
sub max-map is export { (1, 2).map({ $n max= 9 }).eager; $n }
sub max-map-arg($z) is export { (1, 2).map({ $n max= 9 }).eager; $n }
sub max-loop is export { for 1, 2 { $n max= 9 }; $n }
sub max-iff is export { if 1 { $n max= 9 }; $n }
sub max-inner is export { sub i { $n max= 9 }; i(); $n }
sub max-thread is export { (start { $n max= 9 }).result; $n }
sub max-gath is export { (gather { $n max= 9; take 1 }).eager; $n }
sub max-giv is export { given 3 { $n max= 9 }; $n }
sub rep-direct is export { $n x= 2; $n }
sub rep-direct-arg($z) is export { $n x= 2; $n }
sub rep-bare is export { { $n x= 2 }(); $n }
sub rep-code is export { my &c = { $n x= 2 }; c(); $n }
sub rep-code-arg($z) is export { my &c = { $n x= 2 }; c(); $n }
sub rep-map is export { (1, 2).map({ $n x= 2 }).eager; $n }
sub rep-map-arg($z) is export { (1, 2).map({ $n x= 2 }).eager; $n }
sub rep-loop is export { for 1, 2 { $n x= 2 }; $n }
sub rep-iff is export { if 1 { $n x= 2 }; $n }
sub rep-inner is export { sub i { $n x= 2 }; i(); $n }
sub rep-thread is export { (start { $n x= 2 }).result; $n }
sub rep-gath is export { (gather { $n x= 2; take 1 }).eager; $n }
sub rep-giv is export { given 3 { $n x= 2 }; $n }
sub cat-direct is export { $n ~= "1"; $n }
sub cat-direct-arg($z) is export { $n ~= "1"; $n }
sub cat-bare is export { { $n ~= "1" }(); $n }
sub cat-code is export { my &c = { $n ~= "1" }; c(); $n }
sub cat-code-arg($z) is export { my &c = { $n ~= "1" }; c(); $n }
sub cat-map is export { (1, 2).map({ $n ~= "1" }).eager; $n }
sub cat-map-arg($z) is export { (1, 2).map({ $n ~= "1" }).eager; $n }
sub cat-loop is export { for 1, 2 { $n ~= "1" }; $n }
sub cat-iff is export { if 1 { $n ~= "1" }; $n }
sub cat-inner is export { sub i { $n ~= "1" }; i(); $n }
sub cat-thread is export { (start { $n ~= "1" }).result; $n }
sub cat-gath is export { (gather { $n ~= "1"; take 1 }).eager; $n }
sub cat-giv is export { given 3 { $n ~= "1" }; $n }
sub dor-direct is export { $n //= 8; $n }
sub dor-direct-arg($z) is export { $n //= 8; $n }
sub dor-bare is export { { $n //= 8 }(); $n }
sub dor-code is export { my &c = { $n //= 8 }; c(); $n }
sub dor-code-arg($z) is export { my &c = { $n //= 8 }; c(); $n }
sub dor-map is export { (1, 2).map({ $n //= 8 }).eager; $n }
sub dor-map-arg($z) is export { (1, 2).map({ $n //= 8 }).eager; $n }
sub dor-loop is export { for 1, 2 { $n //= 8 }; $n }
sub dor-iff is export { if 1 { $n //= 8 }; $n }
sub dor-inner is export { sub i { $n //= 8 }; i(); $n }
sub dor-thread is export { (start { $n //= 8 }).result; $n }
sub dor-gath is export { (gather { $n //= 8; take 1 }).eager; $n }
sub dor-giv is export { given 3 { $n //= 8 }; $n }
sub or-direct is export { $n ||= 8; $n }
sub or-direct-arg($z) is export { $n ||= 8; $n }
sub or-bare is export { { $n ||= 8 }(); $n }
sub or-code is export { my &c = { $n ||= 8 }; c(); $n }
sub or-code-arg($z) is export { my &c = { $n ||= 8 }; c(); $n }
sub or-map is export { (1, 2).map({ $n ||= 8 }).eager; $n }
sub or-map-arg($z) is export { (1, 2).map({ $n ||= 8 }).eager; $n }
sub or-loop is export { for 1, 2 { $n ||= 8 }; $n }
sub or-iff is export { if 1 { $n ||= 8 }; $n }
sub or-inner is export { sub i { $n ||= 8 }; i(); $n }
sub or-thread is export { (start { $n ||= 8 }).result; $n }
sub or-gath is export { (gather { $n ||= 8; take 1 }).eager; $n }
sub or-giv is export { given 3 { $n ||= 8 }; $n }
sub meth-direct is export { $n .= succ; $n }
sub meth-direct-arg($z) is export { $n .= succ; $n }
sub meth-bare is export { { $n .= succ }(); $n }
sub meth-code is export { my &c = { $n .= succ }; c(); $n }
sub meth-code-arg($z) is export { my &c = { $n .= succ }; c(); $n }
sub meth-map is export { (1, 2).map({ $n .= succ }).eager; $n }
sub meth-map-arg($z) is export { (1, 2).map({ $n .= succ }).eager; $n }
sub meth-loop is export { for 1, 2 { $n .= succ }; $n }
sub meth-iff is export { if 1 { $n .= succ }; $n }
sub meth-inner is export { sub i { $n .= succ }; i(); $n }
sub meth-thread is export { (start { $n .= succ }).result; $n }
sub meth-gath is export { (gather { $n .= succ; take 1 }).eager; $n }
sub meth-giv is export { given 3 { $n .= succ }; $n }
