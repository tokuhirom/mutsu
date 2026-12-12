use Test;

# Under `no strict`, a method that mutates an undeclared array or hash in
# place auto-declares the package variable, as an assignment does (#20717).
# Expected answers are rakudo 2026.11's.

plan 9;

no strict;

@x.push(3);
is-deeply @x, [3], '.push on an undeclared array';

%y<a>.push(1);
is-deeply %y, {a => [1]}, '.push on an element of an undeclared hash';

@v.append(1, 2);
is-deeply @v, [1, 2], '.append on an undeclared array';

@u.unshift(9);
is-deeply @u, [9], '.unshift on an undeclared array';

{ @in.push(4) }
is-deeply @in, [4], 'a push in a block outlives the block';

sub f { @sf.push(5) }
f();
is-deeply @sf, [5], 'a push in a routine reaches the package variable';

@x.push(4);
is @x.elems, 2, 'a later push keeps the same variable';

is @OUR::x.elems, 2, 'the variable is the package one';

is @never.elems, 0, 'a read alone yields an empty array';
