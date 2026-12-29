use Test;

plan 13;

my %h = a => 1;
$_ = 7 for <y>.map({ %h{$_} });
is %h<y>, 7, 'a store through the topic creates the entry';
for <q>.map({ %h{$_} }) -> $x is rw { $x = 8 }
is %h<q>, 8, 'an rw parameter can bind the missing entry';
is %h<a>, 1, 'unrelated keys survive';

my @bound := <b c>.map({ %h{$_} }).List;
nok @bound[0].defined, 'a missing value is undefined';
nok %h<b>:exists, 'reading the result did not insert the key';
@bound[0] = 9;
is %h<b>, 9, 'the List retains its missing element container';
@bound[0] = 11;
is %h<b>, 11, 'a second write still reaches the hash';
nok %h<c>:exists, 'only the written key is inserted';

my $seq = <s>.map({ %h{$_} });
$seq[0] = 13;
is %h<s>, 13, 'a Seq element store reaches the deferred entry';
my @single := <t>.map({ %h{$_} }).List;
@single[0] = 14;
is %h<t>, 14, 'a single item List also writes through the cell';

my $alias := <z>.map({ %h{$_} }).head;
$alias = 10;
is %h<z>, 10, 'head returns a writable element';
my @copy = <absent>.map({ %h{$_} });
@copy[0] = 12;
nok %h<absent>:exists, 'an array assignment copies values';
my %defaults is default(42);
is <absent>.map({ %defaults{$_} }).head, 42, 'a read observes the hash default';
