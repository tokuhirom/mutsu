# Every kind of store to variables of a file, of packages inside it and of a class.
unit module TempClash;
our $n = "F"; our $i = 1;
our sub our-set { $n = $n ~ "-"; "$n $i" }
our sub our-cat { $n ~= "+"; "$n $i" }
our sub our-sub { $n ~~ s/F/G/; $n ~~ s/G/F/; "$n $i" }
our sub our-list { ($n, $i) = $n ~ ".", $i + 1; "$n $i" }
our sub our-meth { $n .= uc; "$n $i" }
our sub our-post { $i++; "$n $i" }
our sub our-pre { ++$i; "$n $i" }
our sub our-add { $i += 2; "$n $i" }
our sub our-num { $i = 50; "$n $i" }
our sub our-min { $i min= 30; "$n $i" }
our sub our-dec { $i--; "$n $i" }
our sub our-or { $i ||= 9; "$n $i" }
our sub our-dor { $i //= 9; "$n $i" }
our sub our-swp { ($n, $i) = ($i, $n); ($n, $i) = ($i, $n); "$n $i" }
our sub our-blk { { $n ~= "b"; $i++ }(); "$n $i" }
our sub our-map { (1, 2).map({ $i += $_; $n ~= $_ }).eager; "$n $i" }
our sub our-iff { if $i { $i++; $n = $n ~ "i" }; "$n $i" }
my $fn = "F"; my $fi = 1;
our sub file-set { $fn = $fn ~ "-"; "$fn $fi" }
our sub file-cat { $fn ~= "+"; "$fn $fi" }
our sub file-sub { $fn ~~ s/F/G/; $fn ~~ s/G/F/; "$fn $fi" }
our sub file-list { ($fn, $fi) = $fn ~ ".", $fi + 1; "$fn $fi" }
our sub file-meth { $fn .= uc; "$fn $fi" }
our sub file-post { $fi++; "$fn $fi" }
our sub file-pre { ++$fi; "$fn $fi" }
our sub file-add { $fi += 2; "$fn $fi" }
our sub file-num { $fi = 50; "$fn $fi" }
our sub file-min { $fi min= 30; "$fn $fi" }
our sub file-dec { $fi--; "$fn $fi" }
our sub file-or { $fi ||= 9; "$fn $fi" }
our sub file-dor { $fi //= 9; "$fn $fi" }
our sub file-swp { ($fn, $fi) = ($fi, $fn); ($fn, $fi) = ($fi, $fn); "$fn $fi" }
our sub file-blk { { $fn ~= "b"; $fi++ }(); "$fn $fi" }
our sub file-map { (1, 2).map({ $fi += $_; $fn ~= $_ }).eager; "$fn $fi" }
our sub file-iff { if $fi { $fi++; $fn = $fn ~ "i" }; "$fn $fi" }
module Pkg { my $n = "F"; my $i = 1;
our sub pkg-set { $n = $n ~ "-"; "$n $i" }
our sub pkg-cat { $n ~= "+"; "$n $i" }
our sub pkg-sub { $n ~~ s/F/G/; $n ~~ s/G/F/; "$n $i" }
our sub pkg-list { ($n, $i) = $n ~ ".", $i + 1; "$n $i" }
our sub pkg-meth { $n .= uc; "$n $i" }
our sub pkg-post { $i++; "$n $i" }
our sub pkg-pre { ++$i; "$n $i" }
our sub pkg-add { $i += 2; "$n $i" }
our sub pkg-num { $i = 50; "$n $i" }
our sub pkg-min { $i min= 30; "$n $i" }
our sub pkg-dec { $i--; "$n $i" }
our sub pkg-or { $i ||= 9; "$n $i" }
our sub pkg-dor { $i //= 9; "$n $i" }
our sub pkg-swp { ($n, $i) = ($i, $n); ($n, $i) = ($i, $n); "$n $i" }
our sub pkg-blk { { $n ~= "b"; $i++ }(); "$n $i" }
our sub pkg-map { (1, 2).map({ $i += $_; $n ~= $_ }).eager; "$n $i" }
our sub pkg-iff { if $i { $i++; $n = $n ~ "i" }; "$n $i" }
}
module Opk { our $n = "F"; our $i = 1;
our sub opk-set { $n = $n ~ "-"; "$n $i" }
our sub opk-cat { $n ~= "+"; "$n $i" }
our sub opk-sub { $n ~~ s/F/G/; $n ~~ s/G/F/; "$n $i" }
our sub opk-list { ($n, $i) = $n ~ ".", $i + 1; "$n $i" }
our sub opk-meth { $n .= uc; "$n $i" }
our sub opk-post { $i++; "$n $i" }
our sub opk-pre { ++$i; "$n $i" }
our sub opk-add { $i += 2; "$n $i" }
our sub opk-num { $i = 50; "$n $i" }
our sub opk-min { $i min= 30; "$n $i" }
our sub opk-dec { $i--; "$n $i" }
our sub opk-or { $i ||= 9; "$n $i" }
our sub opk-dor { $i //= 9; "$n $i" }
our sub opk-swp { ($n, $i) = ($i, $n); ($n, $i) = ($i, $n); "$n $i" }
our sub opk-blk { { $n ~= "b"; $i++ }(); "$n $i" }
our sub opk-map { (1, 2).map({ $i += $_; $n ~= $_ }).eager; "$n $i" }
our sub opk-iff { if $i { $i++; $n = $n ~ "i" }; "$n $i" }
}
class Cls { my $n = "F"; my $i = 1;
our sub cls-set { $n = $n ~ "-"; "$n $i" }
our sub cls-cat { $n ~= "+"; "$n $i" }
our sub cls-sub { $n ~~ s/F/G/; $n ~~ s/G/F/; "$n $i" }
our sub cls-list { ($n, $i) = $n ~ ".", $i + 1; "$n $i" }
our sub cls-meth { $n .= uc; "$n $i" }
our sub cls-post { $i++; "$n $i" }
our sub cls-pre { ++$i; "$n $i" }
our sub cls-add { $i += 2; "$n $i" }
our sub cls-num { $i = 50; "$n $i" }
our sub cls-min { $i min= 30; "$n $i" }
our sub cls-dec { $i--; "$n $i" }
our sub cls-or { $i ||= 9; "$n $i" }
our sub cls-dor { $i //= 9; "$n $i" }
our sub cls-swp { ($n, $i) = ($i, $n); ($n, $i) = ($i, $n); "$n $i" }
our sub cls-blk { { $n ~= "b"; $i++ }(); "$n $i" }
our sub cls-map { (1, 2).map({ $i += $_; $n ~= $_ }).eager; "$n $i" }
our sub cls-iff { if $i { $i++; $n = $n ~ "i" }; "$n $i" }
}
