use Test;

# A trait written twice on one declaration is one of rakudo's "Potential
# difficulties", and the later one wins (#23084).

plan 13;

sub worries(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $out = $proc.out.slurp(:close).chomp;
    ($proc.err.slurp(:close).comb(/"Duplicate 'is " (\w+) "' trait"/), $out)
}
sub check(Str $code, Int $count, Str $out, Str $desc, Str :$trait = 'default') {
    is-deeply worries($code), ("Duplicate 'is $trait' trait" xx $count, $out), $desc;
}

check 'my $x is default(1) is default(2) = Nil; print $x', 1, '2', 'a scalar';
check 'my @x is default(1) is default(2); print @x[3]', 1, '2', 'an array';
check 'our $x is default(1) is default(2) is default(3) = Nil; print $x', 2, '3', 'once per repetition';
check 'my ($a is default(1), $b) is default(2) = Nil, Nil; print $a, $b', 1, '22',
    'an element and its group';
check 'my ($a is default(1) is default(4), $b) = Nil, Nil; print $a', 1, '4', 'an element';
check 'my ($a, $b) is default(1) is default(2) = Nil, Nil; print $a, $b', 2, '22',
    'a group, once per variable';
check 'class A { has $.x is default(1) is default(2) }; print A.new.x', 1, '2', 'an attribute';
check 'class A { has $.x is rw is rw }; print A.new(x => 1).x', 1, '1', :trait<rw>, '`is rw` of one';
check 'class A { has ($.x, $.y) is default(1) is default(2) }; print 1', 2, '1', 'a group of attributes';
check 'class A is rw is rw { }; print 1', 1, '1', :trait<rw>, 'a class';
check 'role A is rw is rw { }; print 1', 1, '1', :trait<rw>, 'a role';
check 'my $x is dynamic is dynamic; print 1', 0, '1', '`is dynamic` is no worry';
check 'my $x is default(1); my $y is default(2) = Nil; print $y', 0, '2', 'nor are two declarations';
