our $n is export = 1;
our @a is export = 1, 2;
our %h is export = k => 1;
sub peek is export { "$n @a[] %h<k>" }
sub again is export { $n = 1; @a = 1, 2; %h = k => 1 }
