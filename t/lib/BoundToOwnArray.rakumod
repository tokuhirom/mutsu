unit module BoundToOwnArray;

our @a = 10, 20;
our %h = a => 1;
my @m = 1, 2;
sub binds is export { my @l := @a; 1 }
sub binds-and-temps is export { my @l := @a; @l.push(5); temp @a = 1; @l.elems }
sub binds-and-fills is export { my @l := @a; @a = 3, 4; @l.List }
sub binds-in-a-block is export { { my $l := @a; @a[0] = 7 }; 1 }
sub binds-a-hash is export { my %l := %h; %h = b => 2; %l.Map }
sub binds-the-files is export { my @l := @m; @m[0] = 7; @l.push(8); @m.List }
sub in-a-closure is export { my @l := @m; my &c = { @m.push(3); @l }; c().elems }
