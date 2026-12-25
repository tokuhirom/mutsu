use Test;

plan 35;

# A closure with `@` or `%` parameters, called through a variable.

my @a = 1, 2, 3;
my %h = a => 1, b => 2;
my &sum = -> @l { my $s = 0; for @l { $s += $_ }; $s };
is sum(@a), 6, 'an array variable';
is sum([4, 5]), 9, 'an array literal';
is sum((1, 2)), 3, 'a list';
is sum(1 .. 4), 10, 'a range';
is sum((1, 2).map(* + 1)), 5, 'a lazy sequence';
is sum(()), 0, 'an empty list';
my $item = [1, 2];
is sum($item), 3, 'an array in a scalar variable';

my &first = -> @l { @l[0] };
is first(@a), 1, 'an element';
my &size = -> %o { %o.elems };
is size(%h), 2, 'a hash variable';
is size({ x => 1 }), 1, 'a hash literal';
my &look = -> %o, $k { %o{$k} };
is look(%h, 'b'), 2, 'a hash and a scalar';

my &push-to = -> @l, $x { @l.push($x) };
push-to(@a, 4);
is @a.join(','), '1,2,3,4', 'a push reaches the caller';
my &store = -> @l, $i { @l[$i] = 9; 1 };
store(@a, 0);
is @a[0], 9, 'so does an element store';
my &put-in = -> %o { %o<c> = 3; %o<a>++; 1 };
put-in(%h);
is %h<c> ~ %h<a>, '32', '... into a hash';
dies-ok { store((1, 2), 0) }, 'a list has no container to store in';
is (try { push-to((1, 2), 0); 'no' }) // 'died', 'died', '... nor can it grow';

my &same = -> @l { @l };
ok same(@a) =:= @a, 'the caller\'s own array comes back';
my &keep = -> @l { my @c = @l; @c.push(0); @c.elems };
is keep(@a), 5, 'a copy in the body';
is @a.elems, 4, '... leaves the argument';

throws-like { sum(5) }, X::TypeCheck::Binding::Parameter, 'a number is not Positional';
throws-like { size([1, 2]) }, X::TypeCheck::Binding::Parameter, 'an array is not Associative';
dies-ok { sum() }, 'no argument';
dies-ok { sum(@a, 1) }, 'too many';

my Int @typed = 1, 2;
is sum(@typed), 3, 'a typed array';
my &push-str = -> @l { @l.push('x') };
dies-ok { push-str(@typed) }, '... checks what is pushed';
my Int %th = a => 1;
my &store-str = -> %o { %o<b> = 'x' };
dies-ok { store-str(%th) }, '... and a typed hash what is stored';

sub outer() {
    my Str @l = 'a', 'b';
    push-str([1]) ~ @l.join
}
is outer(), '1 xab', 'a typed variable of the caller with the parameter\'s name';

class Box { has @.items = 1, 2; method each(&f) { f(@!items) } }
is Box.new.each(&sum), 3, 'an attribute';
my &var-name = -> @l { @l.VAR.name };
is var-name(@a), '@a', 'the name of the container';

my &rec = -> @l { @l.elems > 1 ?? @l[0] + rec(@l[1 .. *]) !! @l[0] };
is rec([1, 2, 3]), 6, 'a recursive closure';
is (^3).map(-> $i { sum([$i, 1]) }).join(','), '1,2,3', 'called from another closure';
my &two = -> @x, @y { @x.elems * 10 + @y.elems };
is two(@a, [1]), 41, 'two arrays';
is two([1], (1, 2)), 12, '... an array and a list';
my @nested = [1, 2], [3, 4];
is @nested.map(&sum).join(','), '3,7', 'given to `.map`';
is @nested.map({ sum($_) }).join(','), '3,7', '... through a block';
