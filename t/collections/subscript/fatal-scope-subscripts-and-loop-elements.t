use Test;

# In a `try` block or under `use fatal`, a subscript is a call: a Failure it
# answers is thrown. A loop throws the element that is one (#23331). Measured
# on rakudo 2026.11.

my $failure = "x" + 1;
my @s = $failure, 2;
my %h = a => $failure;
my @nested = [$failure, 2], 3;
my $i = 0;
my @both = 0, 1;
sub lets-through(\x) { 1 }

sub throws(&code, $what) {
    my $reached = False;
    code({ $reached = True });
    nok $reached, "$what throws";
}
sub passes(&code, $what) {
    my $reached = False;
    code({ $reached = True });
    ok $reached, "$what goes on";
}

throws -> &r { try { my $x = @s[0]; r } }, 'an element';
throws -> &r { try { my $x = @s[$i]; r } }, 'an element at a variable index';
throws -> &r { try { my $x := @s[0]; r } }, 'a bound element';
throws -> &r { try { my $x = %h<a>; r } }, 'a hash value';
throws -> &r { try { my $x = @nested[0][0]; r } }, 'a nested element';
throws -> &r { try { my $x = @nested[0;0]; r } }, 'a multi-dimensional element';
throws -> &r { try { lets-through(@s[0]); r } }, 'an argument';
throws -> &r { try { @s[0].defined; r } }, 'a receiver';
throws -> &r { try { my $x = (@s[0], 1); r } }, 'a list item';
throws -> &r { try { given @s[0] { r } } }, 'a topic';
throws -> &r { try { r() given @s[0]; 1 } }, 'the topic of a modifier';
throws -> &r { try { r() without @s[0]; 1 } }, 'the operand of a without modifier';
throws -> &r { use fatal; try { my $x = @s[0]; r } }, 'an element under use fatal';

throws -> &r { try { my $x = @s[0, 1]; r } }, 'a slice';
throws -> &r { try { my $x = @s[@both]; r } }, 'a slice by an array';
throws -> &r { try { my $x = @s[0 .. *-1]; r } }, 'a slice by a range';
throws -> &r { try { my $x = (@s[0, 1] // 5); r } }, 'a slice tested for definedness';
throws -> &r { try { my $x = @s[0]:v; r } }, 'an element with :v';
throws -> &r { try { my $x = @s[0, 1]:v; r } }, 'a slice with :v';
throws -> &r { try { my $x = @s[0, 1]:k; r } }, 'a slice with :k';
throws -> &r { try { my $x = @s[*]:kv; r } }, 'a whole slice with :kv';

passes -> &r { try { my $x = (@s[0] // 5); r } }, 'an element tested for definedness';
passes -> &r { try { if @s[0] { }; r } }, 'an element tested for truth';
passes -> &r { try { my $x = @s[*]; r } }, 'a whole slice';
passes -> &r { try { my $x = %h<a b>; r } }, 'a hash slice';
passes -> &r { try { my ($a, $b) = @s; r } }, 'a list assignment';
passes -> &r { try { my ($a, $b) := @s; r } }, 'a list binding';
passes -> &r { my $x = @s[0]; r }, 'an element outside a fatal scope';

throws -> &r { try { for @s { r }; 1 } }, 'a loop';
throws -> &r { try { for @s -> $x { r }; 1 } }, 'a loop with a parameter';
throws -> &r { try { for @s -> \x { r }; 1 } }, 'a loop with a raw parameter';
throws -> &r { try { r() for @s; 1 } }, 'a loop modifier';
throws -> &r { try { for @s.map({ $_ }) { r }; 1 } }, 'a loop over a map';
throws -> &r { try { for lazy @s { r }; 1 } }, 'a loop over a lazy list';
passes -> &r { try { for @s -> $x, $y { r }; 1 } }, 'a loop with two parameters';
passes -> &r { try { for @s { r; NEXT { } }; 1 } }, 'a loop with a NEXT phaser';
passes -> &r { try { for @s { r; LAST { } }; 1 } }, 'a loop with a LAST phaser';

# What a fatal scope must not change.
{
    my @a = 1, 2;
    sub set($x is rw) { $x = 9 }
    try { set(@a[0]) };
    is-deeply @a, [9, 2], 'an element reaches an is rw parameter';
    try { my $j = 1; set(@a[$j]) };
    is-deeply @a, [9, 9], 'so it does at a variable index';
    try { @a[0, 1].map({ $_ = 6 }).sink };
    is-deeply @a, [6, 6], 'a slice hands out its containers';
    try { $_++ for @a[0, 1] };
    is-deeply @a, [7, 7], 'and to a loop';
    try { my $x := @a[0]; $x = 5 };
    is-deeply @a, [5, 7], 'and to a binding';
}

done-testing;
