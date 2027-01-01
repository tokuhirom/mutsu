unit module UnitConstants;
constant $k = 9;
my constant $own = 4;
constant TERM = 3;
constant $list = [1, 2];
our Int $typed;
our Str @strings;
my $x = 5;
constant $bound := $x;
sub bump($v is rw) { $v = 7 }
sub store(\v) { v = 7 }
sub refused(&c) { (try { c(); 1 }) // 'refused' }
sub tries is export {
    %(
        'assignment'  => refused({ $k = 3 }),
        'increment'   => refused({ $k++ }),
        'op-assign'   => refused({ $k ~= 3 }),
        'bound name'  => refused({ my $n := $k; $n = 3 }),
        'is rw'       => refused({ bump($k) }),
        'raw'         => refused({ store($k) }),
        'loop'        => refused({ for $k { $_++ } }),
        'my constant' => refused({ $own = 3 }),
        'sigilless'   => refused({ TERM = 3 }),
        'an array'    => refused({ $list = 3 }),
    )
}
sub constants is export { ($k, $own, TERM, $list.raku).join('|') }
sub change is export { $x = 6; $list.push(3); "$x $list" }
sub typed is export { $typed }
sub set-typed($v) is export { refused({ $typed = $v }) }
