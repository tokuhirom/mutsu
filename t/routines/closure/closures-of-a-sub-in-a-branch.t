use Test;

# A closure made in a sub that a branch declares closes over the branch's
# variables, not over the file's of the same name.

plan 14;

my $v = 1;
my @v = 1, 2;

if True {
    my $v = 5;
    my @v = 7, 8, 9;
    sub adds { my $c = -> $x { $x + $v }; $c(1) }
    is adds(), 6, 'a closure with a parameter';
    sub maps { (1, 2).map({ $_ + $v }).List }
    is maps(), (6, 7), 'the block of a map';
    sub greps { (4, 5, 6).grep({ $_ == $v }).List }
    is greps(), (5,), 'the block of a grep';
    sub firsts { (1, 5).first({ $_ == $v }) }
    is firsts(), 5, 'the block of a first';
    sub arrays { my $c = -> $i { @v[$i] }; $c(2) }
    is arrays(), 9, 'an array';
    sub writes { my $c = -> $by { $v += $by }; $c(10) }
    writes();
    is $v, 15, 'a write reaches the variable of the branch';
    my sub mine { my $c = sub ($x) { $x + $v }; $c(1) }
    is mine(), 16, 'a my sub and an anonymous sub';
}
is $v, 1, 'the variable of the file is untouched';

unless False {
    my $v = 6;
    sub in-unless { (-> $x { $x + $v })(1) }
    is in-unless(), 7, 'unless';
}

if False { }
else {
    my $v = 7;
    sub in-else { (-> $x { $x + $v })(1) }
    is in-else(), 8, 'else';
}

given 1 {
    my $v = 8;
    sub in-given { (-> $x { $x + $v })(1) }
    is in-given(), 9, 'given';
}

for 2, 3 -> $n {
    my $v = $n * 10;
    sub in-for { (-> $x { $x + $v })(1) }
    is in-for(), $n * 10 + 1, "for, pass $n";
}

sub outside { (-> $x { $x + $v })(1) }
is outside(), 2, 'a sub of the file';
