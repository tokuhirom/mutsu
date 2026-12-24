use Test;

# An exception raised while a deferred list is read reaches the reader. The
# array constructor and the list infixes took it for the end of the list.

plan 11;

sub failing { gather { take 1; die 'inner' } }

throws-like { [gather { take 1; die 'inner' }] }, X::AdHoc, message => 'inner', '[gather …]';
my $listed = failing().list;
throws-like { [$listed.list].elems }, X::AdHoc, message => 'inner', '[$seq.list]';
throws-like { [failing()].elems }, X::AdHoc, message => 'inner', 'a Seq from a sub';
throws-like { [(1, 2).map({ die 'inner' })].elems }, X::AdHoc, message => 'inner', 'a map';
throws-like { (failing() X 1).elems }, X::AdHoc, message => 'inner', 'X';
throws-like { (failing().list X 1).elems }, X::AdHoc, message => 'inner', 'X of a list';
throws-like { (failing().list Z 1, 2, 3).elems }, X::AdHoc, message => 'inner', 'Z of a list';
throws-like { [+] failing() }, X::AdHoc, message => 'inner', '[+]';
throws-like { [max] failing().list }, X::AdHoc, message => 'inner', '[max] of a list';
throws-like { my @a = failing(); @a.elems }, X::AdHoc, message => 'inner', 'an array assignment';
is-deeply [gather { take 1; take 2 }], [1, 2], 'a list without an exception';
