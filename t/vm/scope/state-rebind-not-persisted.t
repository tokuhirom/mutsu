use Test;

# A `:=` rebind of a `state` scalar rebinds the name for that call only: the
# next call of the routine still has the original state container (#22371).

plan 4;

sub g { state $m = 0; my &c = { my $v = 7; $m := $v }; c() if $m == 0; $m++ }
is-deeply (g() xx 3).List, (7, 7, 7), 'a closure rebind of a state scalar does not persist';

sub h { state $m = 0; my $v = 7; $m := $v if $m == 0; $m++ }
is-deeply (h() xx 3).List, (7, 7, 7), 'a direct rebind of a state scalar does not persist';

sub k { state $n = 0; $n++ }
is-deeply (k() xx 3).List, (0, 1, 2), 'a plain state scalar still keeps its value';

sub j { state $n = 0; my &c = { $n += 10 }; c(); $n }
is-deeply (j() xx 3).List, (10, 20, 30), 'a closure assignment to a state scalar persists';
