use Test;

# A closure writing a captured `state` variable writes the state store
# through the cell the slot shares with it; no copy-back at the closure's
# exit is needed (#22366). A plain-stored native buffer state variable still
# keeps a closure's assignment.

plan 7;

sub counter { state $n = 0; my &bump = { $n++ }; bump(); $n }
is-deeply (counter() xx 3).List, (1, 2, 3), 'a closure increments a state scalar';

sub nested { state $n = 0; my &outer = { my &inner = { $n += 10 }; inner() }; outer(); $n }
is-deeply (nested() xx 3).List, (10, 20, 30), 'a nested closure writes a state scalar';

sub pair-of { state $n = 0; my &a = { $n++ }; my &b = { $n += 100 }; a(); b(); $n }
is-deeply (pair-of() xx 2).List, (101, 202), 'sibling closures share one state cell';

sub arr { state @a; my &c = { @a.push: @a.elems }; c(); @a.join(',') }
is-deeply (arr() xx 3).List, ('0', '0,1', '0,1,2'), 'a closure pushes onto a state array';

sub hsh { state %h; my &c = { %h{%h.elems} = 1 }; c(); %h.elems }
is-deeply (hsh() xx 3).List, (1, 2, 3), 'a closure stores into a state hash';

sub buf { state buf8 $b = buf8.new(1); my &c = { $b = buf8.new($b[0] + 1) }; c(); $b[0] }
is-deeply (buf() xx 3).List, (2, 3, 4), 'a closure assigns a native-buffer state scalar';

my @escaped;
sub maker { state $n = 0; @escaped.push: { $n++ }; $n }
maker() for ^2;
@escaped[0]() for ^3;
is maker(), 3, 'an escaped closure writes the state the routine reads next call';
