unit module CapturedByMethods;

my $q = 4;
my %h = a => 1;

class Reader is export {
    my $count = 0;
    my @seen = 7, 8;
    method plus($x)  { $q + $x }
    method key($k)   { %h{$k} }
    method set($v)   { $q = $v }
    method count()   { $count }
    method up()      { $count = $count + 1 }
    method seen($i)  { @seen[$i] }
    method both($x)  { $q + $count + $x }
}

our sub file-q() is export { $q }
