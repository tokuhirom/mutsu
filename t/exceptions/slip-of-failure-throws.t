use Test;

# #19958: `|$f` is `$f.Slip`, and a Failure answers that method call by
# throwing its exception (handled or not), as in rakudo; it is not wrapped
# as one slip item.
plan 7;

throws-like { my $f = Failure.new("q"); my $x = |$f }, X::AdHoc, message => 'q',
    'slipping a Failure throws its exception';
throws-like { my $h = Failure.new("h"); $h.so; my $y = |$h }, X::AdHoc, message => 'h',
    'so does a handled one';
sub b { use fatal; |Failure.new("v") }
throws-like { b() }, X::AdHoc, message => 'v', 'and under use fatal';
sub g(*@a) { @a.elems }
throws-like { g(|Failure.new("z")) }, X::AdHoc, message => 'z', 'in an argument list';
throws-like { my @l = 1, |Failure.new("w") }, X::AdHoc, message => 'w', 'in a list';
is (|Nil).raku, 'slip(Nil,)', 'slipping Nil is still a one-item Slip';
my @ok = |(1, 2), 3;
is @ok, [1, 2, 3], 'slipping a List is unchanged';
