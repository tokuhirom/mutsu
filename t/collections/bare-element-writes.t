use Test;

# An element without a container (`*@x` filled from bare values, `BIND-POS`,
# `BIND-KEY`) refuses every write; a read-modify-write names the value (#23158).

plan 31;

sub bare(*@h) { @h }
sub bound($v) { my @a; @a.BIND-POS(0, $v<>); @a }
sub ro(&code, $name) { throws-like &code, X::Assignment::RO, $name }
sub no-match(&code, $name) { throws-like &code, X::Multi::NoMatch, $name }

{
    my @a;
    @a.BIND-POS(0, 3);
    throws-like { @a[0] = 1 }, X::AdHoc, message => /immutable/, 'a plain store is refused as infix:<=> does';
    throws-like { @a[0] += 1 }, X::Assignment::RO, message => /'immutable Int (3)'/, '+= names the value';
    ro { @a[0] x= 2 }, 'x=';
    ro { @a[0] min= 2 }, 'min=';
    ro { my $i = 0; @a[$i] += 1 }, '+= through a variable index';
    ro { @a[0] .= succ }, '.=';
    ro { (@a[0], my $x) = 1, 2 }, 'list assignment';
    ro { @a[0][0] = 1 }, 'a nested store';
    ro { @a[0][0] += 1 }, 'a nested +=';
    ro { @a[0][0][0] = 1 }, 'a deeper store';
    dies-ok { @a[0]<b> = 1 }, 'a nested associative store';
    ro { @a »+=» 1 }, 'hyper +=';
    ro { @a[0, 0] »+=» 2 }, 'hyper += of a slice';
    ro { @a».=Str }, 'hyper .=';
    no-match { @a»++ }, 'hyper ++';
    is-deeply @a, [3], 'and nothing was written';
}
{
    my @a;
    @a.BIND-POS(0, Any);
    throws-like { @a[0][0] = 1 }, X::Assignment::RO, message => /"'Any' type object"/,
        'an undefined bare element does not vivify';
    my @b;
    @b.BIND-POS(0, [1]);
    lives-ok { @b[0][0] = 5 }, 'an Array in a bare element is still written through';
    is @b[0][0], 5, '... and changed';
}
{
    my %h;
    %h.BIND-KEY('a', 3);
    ro { %h<a> += 1 }, 'a hash entry: +=';
    ro { %h<a> .= Str }, '.=';
    ro { %h »+=» 1 }, 'hyper +=';
    dies-ok { %h<a><b> = 1 }, 'a nested store';
    is %h<a>, 3, 'and nothing was written';
}
{
    my @a = bare-list();
    sub bare-list() { 1, 2 }
    @a[0] += 1;
    @a»++;
    @a »+=» 1;
    is-deeply @a, [4, 4], 'an Array with containers is modified as ever';
    no-match { sub n(*@h) { @h.map({ $_++ }).eager }; n(1, 2) }, '++ in .map';
    no-match { sub n(*@h) { @h.grep({ $_++ }).eager }; n(1, 2) }, '++ in .grep';
    throws-like { sub n(*@h) { @h.map(-> $x is rw { $x = 5 }).eager }; n(1, 2) }, X::Parameter::RW,
        'an rw parameter in .map';
    throws-like { sub n(*@h) { @h.grep(-> $x is rw { $x = 5 }).eager }; n(1, 2) }, X::Parameter::RW,
        '... in .grep';
    my @c = 1, 2;
    @c.map(-> $x is rw { $x *= 2 }).eager;
    is-deeply @c, [2, 4], '... which writes through a container';
    my @d = bound(3);
    @d = @d.map(* + 1);
    is-deeply @d, [4], 'and the array itself can be assigned';
}
