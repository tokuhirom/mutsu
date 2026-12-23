use Test;

# `with %h<a> { $_ = ... }` as the last statement of a block or routine wrote
# to a copy of the element (#23276).

my %h = a => 1, b => {c => 1};
my $block = { with %h<a> { $_ = 2 } };
$block();
is %h<a>, 2, 'the last statement of a block';

sub routine { with %h<a> { $_ = 3 } }
routine;
is %h<a>, 3, 'of a routine';

$block = { with %h<b><c> { $_++ } };
$block();
is %h<b><c>, 2, 'a nested element';

$block = { without %h<z> { $_ = 5 } };
$block();
is %h<z>, 5, 'without creates the element';

$block = { with %h<none> { $_ = 1 } else { $_ = 6 } };
$block();
is %h<none>, 6, 'the else block';

sub mutate(\x) { x = 9 }
with %h<a> { mutate($_) }
is %h<a>, 9, 'a bare $_ argument is the element';
%h<a> = 1;
$block = { with %h<a> { mutate($_) } };
$block();
is %h<a>, 9, 'also in value position';

my %typed := my Int % = a => 1;
$block = { with %typed<a> { $_ = 'x' } };
dies-ok { $block() }, 'a typed element refuses the value';
is %typed<a>, 1, 'and keeps its own';

$block = { with %h<missing> { 1 } };
$block();
my $other = 1;
given $other { $_ = 2 }
is $other, 2, 'an untaken with leaves the next topic alone';
nok %h<missing>:exists, 'and creates nothing';

done-testing;
