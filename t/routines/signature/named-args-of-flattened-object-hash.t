use Test;

# What a `*%o` holds for `f(|%h)` when `%h` is no plain Hash, or the slurpy is
# `is raw` (#23285).

plan 9;

sub fl(*%o)            { %o<x> = 7 }
sub raw(*%o is raw)    { %o<x> = 7 }
sub fl-int(*%o)        { %o<1> = 7 }
sub adds(*%o)          { %o<y> = 7; %o.elems }

my %a = x => 1;
raw(|%a);
is %a<x>, 7, 'an `is raw` slurpy holds the elements of the hash';

class M { method m(*%o is raw) { %o<x> = 7 } }
my %b = x => 1;
M.m(|%b);
is %b<x>, 7, 'and so does the one of a method';

my %c := :{ x => 1 };
fl(|%c);
is %c<x>, 7, 'an object hash';

my %d := :{ 1 => 1 };
fl-int(|%d);
is %d{1}, 7, 'an object hash with a key that is no Str';

my Int %e{Any} = x => 1;
fl(|%e);
is %e<x>, 7, 'a typed object hash';

my %m is Map = x => 1;
throws-like { fl(|%m) }, X::AdHoc, message => /immutable/, 'the value of a Map is in no container';
is %m<x>, 1, 'and the Map keeps it';
is adds(|%m), 2, 'the slurpy itself takes a new key';
throws-like { raw(x => 1) }, X::AdHoc, message => /immutable/, 'a plain value given to an `is raw` slurpy';
