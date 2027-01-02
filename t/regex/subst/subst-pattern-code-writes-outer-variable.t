use Test;

# Code in the pattern of an `s///` or `S///` changes the variables of the code
# around it, also out of a sub or a closure (#26181).

plan 19;

my $n = 0;
sub plain  { my $s = "x"; $s ~~ s/x { $n++ }/y/; $s }
sub global { my $s = "xx"; $s ~~ s:g/x { $n++ }/y/; $s }
sub answer { my $s = "x"; $s ~~ S/x { $n++ }/y/ }
sub asked  { my $s = "x"; $s ~~ s/x <?{ $n++; True }>/y/; $s }
sub topic  { $_ = "x"; s/x { $n++ }/y/; $_ }
sub mapped { my @a = <x x>; @a.map({ s/x { $n++ }/y/ }).eager; @a.join }
sub thread { await start { my $s = "x"; $s ~~ s/x { $n++ }/y/; $s } }

sub beside(&f) { my $n = 50; f(); $n }

for (&plain, 'y', 1), (&global, 'yy', 2), (&answer, 'y', 1), (&asked, 'y', 1),
    (&topic, 'y', 1), (&mapped, 'yy', 2), (&thread, 'y', 1) -> (&f, $text, $count) {
    $n = 0;
    is f(), $text, "&f.name(): the text";
    is $n, $count, "&f.name(): the variable is changed";
}

$n = 0;
is beside(&plain), 50, 'a variable of the name in the caller stays';
is $n, 1, '... and the one of the file is changed';

sub closure {
    my $n = 0;
    my $c = { my $s = "x"; $s ~~ s/x { $n++ }/y/ };
    $c() for ^3;
    $n
}
is closure(), 3, 'the variable of the sub around a closure';

my $own = do { my $n = 5; sub { my $s = "x"; $s ~~ s/x { $n++ }/y/; $n } };
is ($own(), $own()).join(','), '6,7', 'the variable of a block that is over';

sub declares { my $s = "x"; $s ~~ s/x { my $n = 5; $n++ }/y/; $n }
$n = 1;
is declares(), 1, 'a variable of the code itself';
