use Test;

plan 4;

sub tester(:$a, :$b, :$c) {
    "a$a b$b c$c";
}

my $w = &tester.assuming(b => 'x');
is $w(a => 'w', c => 'y'), 'aw bx cy', 'currying one named argument works';

my $v = $w.assuming(c => 'z');
is $v(a => 'q'), 'aq bx cz', 'currying can chain on already-curried callable';

dies-ok { (sub { }).assuming(:a) }, 'unexpected named primer dies';

dies-ok { (sub (Str :$a!) { }).assuming(:a) }, 'typed named primer mismatch dies';
