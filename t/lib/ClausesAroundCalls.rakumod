# Bodies that hold a `when` and call `c` outside of it. The word for leaving
# them early must not appear here: the modules that use it are loaded later.
unit module ClausesAroundCalls;
sub run-it(&c) is export { c(); when 99 { }; 7 }
sub in-given(&c) is export { my $r = 1; given 1 { c(); $r = 2; when 99 { } }; $r }
sub do-given(&c) is export { my $r = do given 1 { my $a = c(); when 99 { 8 }; 9 }; $r }
sub in-block(&c) is export { my @l; { c(); @l.push: 1; when 99 { } }; @l.push: 2; @l.join }
sub do-block(&c) is export { my $r = do { c(); when 99 { 8 }; 9 }; $r }
sub in-if(&c) is export { my @l; if 1 { c(); @l.push: 1; when 99 { } }; @l.push: 2; @l.join }
sub in-for(&c) is export { my @l; for 1,2 { c() if $_ == 1; @l.push: $_; when 99 { } }; @l.join }
sub do-for(&c) is export { (do for 1,2 { c() if $_ == 1; when 99 { 0 }; $_ * 10 }).join(",") }
sub in-map(&c) is export { (1,2).map({ c() if $_ == 1; when 99 { 0 }; $_ * 10 }).join(",") }
sub in-while(&c) is export { my $i = 0; my @l; while $i++ < 2 { c() if $i == 1; @l.push: $i; when 99 { } }; @l.join }
class K is export { method m(&c) { c(); when 99 { }; 7 } }
sub nested(&c) is export { sub inner { c(); 3 }; inner(); when 99 { }; 4 }
sub clo(&c) is export { my &f = { c(); when 99 { 1 }; 6 }; f(1) }
sub hit(&c) is export { my @l; given 5 { my $q = 1; when 5 { @l.push: 'five' }; c() }; @l.push: 'end'; @l.join(',') }
sub hit2(&c) is export { my $r = do given 5 { my $q = 1; when 5 { 'five' }; c() }; $r }
