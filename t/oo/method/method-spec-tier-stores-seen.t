use Test;
# What a `try` body and a reversed loop see of stores, in a method that has
# run often enough to be compiled.
plan 10;

sub fails { fail "boom" }
my $kept = fails();

class Try {
    has $.x is rw;
    has @.l;
    method attr($v) { (try { $!x = $v; 'stored' }) // 'threw' }
    method list(@v) { (try { @!l = @v; 'stored' }) // 'threw' }
}
sub local-store($v) { my $x; (try { $x = $v; 'stored' }) // 'threw' }
sub decl-store($v)  { (try { my $x = $v; 'stored' }) // 'threw' }
sub outer-store($v) { my $x; my $c = -> { $x = $v; 'stored' }; (try { $c() }) // 'threw' }
sub fresh-failure   { my $x; (try { $x = fails(); 'stored' }) // 'threw' }

my %seen;
for ^50 {
    %seen<attr>{Try.new.attr($kept)}++;
    %seen<list>{Try.new.list([$kept, 1])}++;
    %seen<local>{local-store($kept)}++;
    %seen<decl>{decl-store($kept)}++;
    %seen<outer>{outer-store($kept)}++;
    %seen<fresh>{fresh-failure()}++;
}
is %seen<attr>.keys,  'stored', 'an attribute store in `try` keeps an existing Failure';
is %seen<list>.keys,  'stored', 'a list store in `try` keeps an existing Failure';
is %seen<local>.keys, 'stored', 'a scalar store in `try` keeps an existing Failure';
is %seen<decl>.keys,  'stored', 'a declaration in `try` keeps an existing Failure';
is %seen<outer>.keys, 'stored', 'a captured variable store under `try` keeps an existing Failure';
is %seen<fresh>.keys, 'threw',  'the call that returns the Failure throws in `try`';
$kept.so;

class Rev {
    has @.st;
    method poke { @!st[0] = 50; 1 }
    method by-call  { my $s = 0; for @!st.reverse -> $v { self.poke; $s += $v }; $s }
    method direct   { my $s = 0; for @!st.reverse -> $v { @!st[0] = 70; $s += $v }; $s }
    method swap     { my $s = ''; for @!st.reverse -> $v { @!st[0] = [8, 9]; $s ~= $v.join('-') ~ ';' }; $s }
    method plain    { my $s = ''; for @!st.reverse -> $v { $s ~= $v }; $s }
}
my %rev;
for ^600 {
    %rev<call>{Rev.new(st => [1, 2, 3]).by-call}++;
    %rev<direct>{Rev.new(st => [1, 2, 3]).direct}++;
    %rev<swap>{Rev.new(st => [1, 2, 3]).swap}++;
    my $again = Rev.new(st => [1, 2, 3]);
    $again.plain;
    %rev<plain>{$again.plain}++;
}
is %rev<call>.keys,   '55',       'a reversed loop sees what a called method stored';
is %rev<direct>.keys, '75',       'a reversed loop sees what its body stored';
is %rev<swap>.keys,   '3;2;8-9;', 'a reversed loop continues when an element becomes an Array';
is %rev<plain>.keys,  '321',      'a reversed loop over elements read before';
