use Test;

plan 33;

# The methods of a role that `does` mixed into an array or a hash answer
# however the aggregate is reached: through `$l`, `\l` and `@l` (#26089).

role Marked {
    method sort(|) { 'marked' }
    method Str { 'marked' }
    method Bool { False }
    method Int { 42 }
    method fmt(|) { 'marked' }
    method cache { 'marked' }
    method contains(|) { 'marked' }
}
sub sorted($l) { $l.sort }
sub sorted-by($l) { $l.sort(*.Int) }
sub raw-sorted(\l) { l.sort(*.Int) }
sub at-sorted(@l) { @l.sort }
sub text($l) { $l.Str }
sub truth($l) { $l.Bool }
sub number($l) { $l.Int }
sub formatted($l) { $l.fmt('%d') }
sub cached($l) { $l.cache }
sub holds($l) { $l.contains('1') }

{
    my @m = 3, 1;
    is sorted(@m).join(' '), '1 3', 'a plain array';
    @m does Marked;
    is sorted(@m), 'marked', 'the same routine after `does`';
    is sorted-by(@m), 'marked', '... with a mapper';
    is raw-sorted(@m), 'marked', '... through `\l`';
    is at-sorted(@m), 'marked', '... through `@l`';
    is text(@m), 'marked', 'Str';
    is truth(@m), False, 'Bool';
    is number(@m), 42, 'Int';
    is formatted(@m), 'marked', 'fmt';
    is cached(@m), 'marked', 'cache';
    is holds(@m), 'marked', 'contains';
    my $held = @m;
    is sorted($held), 'marked', 'a scalar that holds the array';
    my $bound := @m;
    is raw-sorted($bound), 'marked', 'one bound to it';
}
{
    my %m = a => 1;
    is sorted(%m).elems, 1, 'a plain hash';
    %m does Marked;
    is sorted(%m), 'marked', 'a hash with the role';
    is text(%m), 'marked', '... Str';
    is number(%m), 42, '... Int';
}
{
    my role Quiet { method other { 1 } }
    my @m = 3, 1;
    @m does Quiet;
    is sorted(@m).join(' '), '1 3', 'a role without the method leaves the built-in one';
    is text(@m), '3 1', '... Str';
    for @m.values { $_++ }
    is @m.join(' '), '4 2', '... and the elements of `.values` are containers';
    for @m.Slip { $_++ }
    is @m.join(' '), '5 3', '... and those of `.Slip`';
}
{
    my role Next { method sort(|) { 'next: ' ~ callsame().join(' ') } }
    my @m = 3, 1;
    @m does Next;
    is sorted(@m), 'next: 1 3', 'callsame reaches the built-in method';
}
{
    my role Push { method push(|) { 'marked' } }
    my @m = 3, 1;
    my $held = @m;
    @m does Push;
    is $held.push(4), 'marked', 'push through a scalar that holds the array';
    is @m.push(4), 'marked', '... and then on the array itself';
    is @m.elems, 2, '... which did not grow';
}
{
    my role Slippy { method Slip { 'marked' } }
    my @m = 3, 1;
    @m does Slippy;
    sub at-slip(@l) { @l.Slip }
    is @m.Slip, 'marked', 'Slip';
    is at-slip(@m), 'marked', '... through `@l`';
}
{
    my role Splice { method splice(|) { 'marked' } }
    my %m = a => 1;
    %m does Splice;
    is %m.splice(0, 1), 'marked', 'splice of a hash';
    my $h = %m;
    is $h.splice(0, 1), 'marked', '... through a scalar';
    my $n = 5 but Splice;
    is $n.splice(0, 1), 'marked', 'splice of a number';
    dies-ok { (5 but Marked).splice(0, 1) }, 'no splice without one';
    my @m = 1, 2;
    @m does Splice;
    is @m.splice(0, 1), 'marked', 'splice of an array';
    is @m.elems, 2, '... which keeps its elements';
}
