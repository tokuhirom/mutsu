unit module OurBesideCallers;

our $n = 100;
our @n = 7, 8;
our %n = a => 1;

sub stores is export { @n = 3, 4; @n.push(5); %n<z>++; $n = 50; $n++; (@n.List, %n<z>, $n) }
sub from-closure is export { my sub g { @n.push(6); %n<k> = 2; $n += 10 }; g(); { @n[0] = 9 }(); (@n.List, %n<k>, $n) }
sub from-gather is export { (gather { @n.push(3); take @n.elems; @n = 4, 5; take @n.elems }).List }
sub from-thread is export { await start { @n.push(3); @n = |@n, 4; %n<g> = 1; @n.elems } }
sub inner-my is export { my @got = @n.List; { my @n = 1; @n.push(2) }; @n.push(8); (|@got, |@n) }
sub calls-back(&c) is export { eager (^3).map({ $n++; c($_) }); $n }
our %m;
sub binds-element(\x) is export { %m<p> := x; 1 }
