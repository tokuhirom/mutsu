use Test;

# An array or a hash that contains itself: comparing and mapping it never ends,
# which is an exception and not a crash (#25249). Rakudo does not finish these.

plan 11;

my @a = 1, 2; @a[0] = @a;
my @b = 1, 2; @b[0] = @b;
my %a; %a<h> = %a;
my %b; %b<h> = %b;

sub refused(&code, $what) {
    throws-like &code, Exception, message => /'Too deep recursion'/, $what;
}

refused { @a cmp @b }, 'cmp of two arrays';
refused { %a cmp %b }, 'cmp of two hashes';
refused { @a before @b }, 'before';
refused { (@a, @b).min }, '.min';
refused { ?(@a ~~ @b) }, 'a smartmatch';
refused { @a.deepmap({ 1 }) }, '.deepmap';
refused { @a »+» 1 }, 'a hyper operator';
refused { @a.List.flat(:hammer) }, '.flat(:hammer)';

is @a.sort.elems, 2, '.sort against a number needs no depth';

my @o = { a => 1 },;
@o[0] = @o[0], (q => 1);
lives-ok { try @o[0].sort.elems }, '.sort of a list beside a pair';

is ([1, [2, 3]] cmp [1, [2, 4]]), Less, 'a comparison after a refused one is right';
