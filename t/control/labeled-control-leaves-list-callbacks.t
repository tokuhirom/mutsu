use Test;

# A `next LABEL` or `last LABEL` in the block of a `.map`, `.grep`, `.first` or
# reduction names a loop of the source, so it leaves the list operation.

plan 15;

my @log;
sub p($x) { @log.push($x); $x }
sub trace(&body) { @log = (); body(); @log.join(" ") }

is trace({ L: for ^3 { (^3).map({ p $_; next L }).eager; p "e" } }), "0 0 0", 'next in a map';
is trace({ L: for ^3 { (^3).map({ p $_; last L }).eager; p "e" } }), "0", 'last in a map';
is trace({ L: for ^3 { my @a = (^3).map({ next L if $_ == 1; p $_ }); p "e" } }), "0 0 0",
    'next after an item';
is trace({ L: for ^3 { my $n = (^3).map({ last L; 1 }).elems; p "e" } }), "", 'a counted map';
is trace({ L: for ^3 { my $n = [+] (^3).map({ last L; 1 }); p "e" } }), "", 'a reduced map';
is trace({ L: for ^3 { my $n = (^3).map({ last L; 1 }).join; p "e" } }), "", 'a joined map';
is trace({ L: for ^3 { for (^3).map({ last L; 1 }) { p "b" }; p "e" } }), "", 'a map a for iterates';
is trace({ L: for ^3 { my @a = map { last L }, ^3; p "e" } }), "", 'the sub form';
is trace({ L: for ^3 { my @a = (^3).grep({ last L }); p "e" } }), "", 'a grep';
is trace({ L: for ^3 { my $f = (^3).first({ last L }); p "e" } }), "", 'a first';
is trace({ my $i = 0; L: while $i++ < 3 { my @a = (^3).map({ next L }); p "e" } }), "", 'a while loop';
is trace({ L: for ^3 { my @a = (^3).map({ M: for ^2 { next L } }); p "e" } }), "",
    'from a labeled loop inside the map';
is trace({ L: for ^2 { my @a = (^3).map({ M: for ^2 { p "m"; next M }; p "n" }); p "e" } }),
    "m m n m m n m m n e m m n m m n m m n e", 'a label of a loop inside the map stays there';
is trace({ for ^2 { my @a = (^3).map({ next if $_ == 1; p $_ }); p "e" } }), "0 2 e 0 2 e",
    'next without a label ends the item';
is trace({ for ^2 { my @a = (^3).map({ last if $_ == 1; p $_ }); p "e" } }), "0 e 0 e",
    'last without a label ends the map';
