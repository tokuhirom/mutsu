use Test;

# A variable that a callback declares under the name of an outer read-only
# parameter leaves the parameter read-only (#23433).

plan 13;

sub refused(&code, $desc) {
    throws-like &code, Exception, "still read-only after $desc",
        message => /readonly/;
}

refused { sub f($p) { my @r = (^3).map({ my $p = $_; $p++; $p }); $p = 4 }; f 1 }, '`.map`';
refused { sub f($p) { my @r = map { my $p = $_; $p++; $p }, ^3; $p = 4 }; f 1 }, '`map`';
refused { sub f($p) { my @r = (^3).grep({ my $p = $_; $p++; $p }); $p = 4 }; f 1 }, '`.grep`';
refused { sub f($p) { my @r = (^3).map({ my $p = $_; next if $p == 1; $p }); $p = 4 }; f 1 }, '`next` in `.map`';
refused { sub f($p) { my @r = (^3).map({ my $p = $_; last if $p == 1; $p }); $p = 4 }; f 1 }, '`last` in `.map`';
refused { sub f($p) { my @r = (^3).map({ my $p = $_; $p++; $p }).List; my $e = @r[2]; $p = 4 }; f 1 }, 'a lazy `.map`';
refused { sub f($p) { my @r = (3, 1, 2).sort({ my $p = -$_; $p }); $p = 4 }; f 1 }, '`.sort`';
refused { sub f($p) { my @r = (1, { my $p = $_; $p++; $p } ... 4); $p = 4 }; f 1 }, '`...`';
refused { sub f($p) { my $m = 'abc' ~~ m/b { my $p = 1; $p++ }/; $p = 4 }; f 1 }, 'a regex code block';
refused { sub f($p) { my $m = 'abc' ~~ m/b <?{ my $p = 1; $p++; True }>/; $p = 4 }; f 1 }, 'a regex assertion';
refused { sub f($p) { my $r = EVAL 'my $p = 3; $p++; $p'; $p = 4 }; f 1 }, '`EVAL`';

sub writable($p is copy) { my @r = (^3).map({ my $p := $_; $p }); $p = 4; $p }
is writable(1), 4, 'a writable parameter stays writable after a callback binds its name';

my $outer = 1;
my @r = (^3).map({ my $p = $_; $outer += $p; $p });
is $outer, 4, 'a callback still writes to outer variables';
