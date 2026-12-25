use Test;

# `substr-rw` of an element or an `is rw` attribute reads and writes through its
# container; a value no container holds is refused (#24077).

plan 14;

{
    my %h = a => 'xyz';
    is %h<a>.substr-rw(0, 1), 'x', 'read of a hash element';
    is substr-rw(%h<a>, 1, 1), 'y', 'the sub form';
    my $r := %h<a>.substr-rw(0, 1);
    $r = 'QQ';
    is %h<a>, 'QQyz', 'a bound one writes the element';
}
{
    my @a = 'xyz', 'abc';
    is @a[0].substr-rw(1, 1), 'y', 'read of an array element';
    my $r := substr-rw(@a[1], 0, 1);
    $r = 'Z';
    is @a[1], 'Zbc', 'the sub form writes';
    @a[0].substr-rw(0, 1) .= uc;
    is @a[0], 'Xyz', '.= through it';
    @a[0].substr-rw(0, 1) ~= '-';
    is @a[0], 'X-yz', '~= through it';
}
{
    class Holder { has $.s is rw = 'abc'; has $.fixed = 'abc' }
    my $o = Holder.new;
    is $o.s.substr-rw(1), 'bc', 'read of an attribute';
    my $r := $o.s.substr-rw(1, 1);
    $r = '!';
    is $o.s, 'a!c', 'a bound one writes the attribute';
    throws-like { $o.fixed.substr-rw(1, 1) }, Exception, message => /'requires a writeable container'/,
        'a read-only attribute';
}
sub text { 'abc' }
throws-like { 'abc'.substr-rw(1, 1) }, Exception, message => /'requires a writeable container'/, 'a literal';
throws-like { substr-rw('abc', 1, 1) }, Exception, message => /'requires a writeable container'/, 'in the sub form';
throws-like { text().substr-rw(1, 1) }, Exception, message => /'requires a writeable container'/, 'a returned value';
{
    my $text = 'def';
    given $text { is .substr-rw(0, 1), 'd', 'the topic' }
}
