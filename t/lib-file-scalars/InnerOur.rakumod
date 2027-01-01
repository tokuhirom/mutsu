# Routines whose inner blocks declare a name of an outer variable, which the
# program that calls them has too. Loaded by
# t/modules/module-variable-beside-an-inner-block-one.t.
unit module InnerOur;
our $n = 1;
our %h;
our @a = 1, 2, 3;
sub reset is export { $n = 1; %h = (); @a = 1, 2, 3 }
sub now is export { ($n, %h, @a).raku }
sub add-blk is export { { my $n = 9; $n.so }; $n += 2; $n }
sub cat-blk is export { { my $n = 9; $n.so }; $n ~= "3"; $n }
sub inc-blk is export { { my $n = 9; $n.so }; $n++; $n }
sub pre-blk is export { { my $n = 9; $n.so }; --$n; $n }
sub set-blk is export { { my $n = 9; $n.so }; $n = 7; $n }
sub rep-blk is export { { my $n = 9; $n.so }; $n = $n ~ "1"; $n }
sub met-blk is export { { my $n = 9; $n.so }; $n .= succ; $n }
sub swp-blk is export { { my $n = 9; $n.so }; ($n, my $) = 6, 1; $n }
sub dor-blk is export { { my $n = 9; $n.so }; $n //= 4; $n }
sub add-do is export { my $r = do { my $n = 9; $n }; $n += 2; "$r/$n" }
sub cat-do is export { my $r = do { my $n = 9; $n }; $n ~= "3"; "$r/$n" }
sub inc-do is export { my $r = do { my $n = 9; $n }; $n++; "$r/$n" }
sub pre-do is export { my $r = do { my $n = 9; $n }; --$n; "$r/$n" }
sub set-do is export { my $r = do { my $n = 9; $n }; $n = 7; "$r/$n" }
sub rep-do is export { my $r = do { my $n = 9; $n }; $n = $n ~ "1"; "$r/$n" }
sub met-do is export { my $r = do { my $n = 9; $n }; $n .= succ; "$r/$n" }
sub swp-do is export { my $r = do { my $n = 9; $n }; ($n, my $) = 6, 1; "$r/$n" }
sub dor-do is export { my $r = do { my $n = 9; $n }; $n //= 4; "$r/$n" }
sub add-own is export { my $r = do { my $n = 40; my &c = { $n += 2; $n }; c() }; "$r/$n" }
sub cat-own is export { my $r = do { my $n = 40; my &c = { $n ~= "3"; $n }; c() }; "$r/$n" }
sub inc-own is export { my $r = do { my $n = 40; my &c = { $n++; $n }; c() }; "$r/$n" }
sub pre-own is export { my $r = do { my $n = 40; my &c = { --$n; $n }; c() }; "$r/$n" }
sub set-own is export { my $r = do { my $n = 40; my &c = { $n = 7; $n }; c() }; "$r/$n" }
sub rep-own is export { my $r = do { my $n = 40; my &c = { $n = $n ~ "1"; $n }; c() }; "$r/$n" }
sub met-own is export { my $r = do { my $n = 40; my &c = { $n .= succ; $n }; c() }; "$r/$n" }
sub swp-own is export { my $r = do { my $n = 40; my &c = { ($n, my $) = 6, 1; $n }; c() }; "$r/$n" }
sub dor-own is export { my $r = do { my $n = 40; my &c = { $n //= 4; $n }; c() }; "$r/$n" }
sub add-both is export { my $r = do { my $n = 40; (1,).map({ $n += 2; $n })[0] }; $n += 2; "$r/$n" }
sub cat-both is export { my $r = do { my $n = 40; (1,).map({ $n ~= "3"; $n })[0] }; $n ~= "3"; "$r/$n" }
sub inc-both is export { my $r = do { my $n = 40; (1,).map({ $n++; $n })[0] }; $n++; "$r/$n" }
sub pre-both is export { my $r = do { my $n = 40; (1,).map({ --$n; $n })[0] }; --$n; "$r/$n" }
sub set-both is export { my $r = do { my $n = 40; (1,).map({ $n = 7; $n })[0] }; $n = 7; "$r/$n" }
sub rep-both is export { my $r = do { my $n = 40; (1,).map({ $n = $n ~ "1"; $n })[0] }; $n = $n ~ "1"; "$r/$n" }
sub met-both is export { my $r = do { my $n = 40; (1,).map({ $n .= succ; $n })[0] }; $n .= succ; "$r/$n" }
sub swp-both is export { my $r = do { my $n = 40; (1,).map({ ($n, my $) = 6, 1; $n })[0] }; ($n, my $) = 6, 1; "$r/$n" }
sub dor-both is export { my $r = do { my $n = 40; (1,).map({ $n //= 4; $n })[0] }; $n //= 4; "$r/$n" }
sub add-loop is export { for 1, 2 { my $n = 9; $n.so }; $n += 2; $n }
sub cat-loop is export { for 1, 2 { my $n = 9; $n.so }; $n ~= "3"; $n }
sub inc-loop is export { for 1, 2 { my $n = 9; $n.so }; $n++; $n }
sub pre-loop is export { for 1, 2 { my $n = 9; $n.so }; --$n; $n }
sub set-loop is export { for 1, 2 { my $n = 9; $n.so }; $n = 7; $n }
sub rep-loop is export { for 1, 2 { my $n = 9; $n.so }; $n = $n ~ "1"; $n }
sub met-loop is export { for 1, 2 { my $n = 9; $n.so }; $n .= succ; $n }
sub swp-loop is export { for 1, 2 { my $n = 9; $n.so }; ($n, my $) = 6, 1; $n }
sub dor-loop is export { for 1, 2 { my $n = 9; $n.so }; $n //= 4; $n }
sub add-temp is export { temp $n = 3; $n += 2; $n }
sub cat-temp is export { temp $n = 3; $n ~= "3"; $n }
sub inc-temp is export { temp $n = 3; $n++; $n }
sub pre-temp is export { temp $n = 3; --$n; $n }
sub set-temp is export { temp $n = 3; $n = 7; $n }
sub rep-temp is export { temp $n = 3; $n = $n ~ "1"; $n }
sub met-temp is export { temp $n = 3; $n .= succ; $n }
sub swp-temp is export { temp $n = 3; ($n, my $) = 6, 1; $n }
sub dor-temp is export { temp $n = 3; $n //= 4; $n }
sub add-tblk is export { { temp $n = 3; $n += 2; $n }() ~ "/$n" }
sub cat-tblk is export { { temp $n = 3; $n ~= "3"; $n }() ~ "/$n" }
sub inc-tblk is export { { temp $n = 3; $n++; $n }() ~ "/$n" }
sub pre-tblk is export { { temp $n = 3; --$n; $n }() ~ "/$n" }
sub set-tblk is export { { temp $n = 3; $n = 7; $n }() ~ "/$n" }
sub rep-tblk is export { { temp $n = 3; $n = $n ~ "1"; $n }() ~ "/$n" }
sub met-tblk is export { { temp $n = 3; $n .= succ; $n }() ~ "/$n" }
sub swp-tblk is export { { temp $n = 3; ($n, my $) = 6, 1; $n }() ~ "/$n" }
sub dor-tblk is export { { temp $n = 3; $n //= 4; $n }() ~ "/$n" }
sub add-let is export { { let $n = 3; $n += 2; Nil }(); $n }
sub cat-let is export { { let $n = 3; $n ~= "3"; Nil }(); $n }
sub inc-let is export { { let $n = 3; $n++; Nil }(); $n }
sub pre-let is export { { let $n = 3; --$n; Nil }(); $n }
sub set-let is export { { let $n = 3; $n = 7; Nil }(); $n }
sub rep-let is export { { let $n = 3; $n = $n ~ "1"; Nil }(); $n }
sub met-let is export { { let $n = 3; $n .= succ; Nil }(); $n }
sub swp-let is export { { let $n = 3; ($n, my $) = 6, 1; Nil }(); $n }
sub dor-let is export { { let $n = 3; $n //= 4; Nil }(); $n }
sub add-plain is export { $n += 2; $n }
sub cat-plain is export { $n ~= "3"; $n }
sub inc-plain is export { $n++; $n }
sub pre-plain is export { --$n; $n }
sub set-plain is export { $n = 7; $n }
sub rep-plain is export { $n = $n ~ "1"; $n }
sub met-plain is export { $n .= succ; $n }
sub swp-plain is export { ($n, my $) = 6, 1; $n }
sub dor-plain is export { $n //= 4; $n }
sub hst-blk is export { { my %h; %h.so }; %h<a> = 1; %h }
sub hinc-blk is export { { my %h; %h.so }; %h<b>++; %h }
sub hnst-blk is export { { my %h; %h.so }; %h<d><e> = 3; %h }
sub hdel-blk is export { { my %h; %h.so }; %h<a>:delete; %h }
sub hmul-blk is export { { my %h; %h.so }; %h{"j"; "k"} = 1; %h }
sub has-blk is export { { my %h; %h.so }; %h = m => 1; %h }
sub ast-blk is export { { my @a; @a.so }; @a[1] = 7; @a }
sub apu-blk is export { { my @a; @a.so }; @a.push(9); @a }
sub arev-blk is export { { my @a; @a.so }; @a .= reverse; @a }
sub aas-blk is export { { my @a; @a.so }; @a = 1, 2; @a }
