use Test;

# A routine returning its read-only parameter (`sub id($v) { $v }`) hands back
# the parameter's value; a Hash or Array built from it gets fresh, writable
# element containers (#21444). The `my &zz` at the end of the file is part of
# the repro: a `&` variable anywhere in the unit changed how the parameter
# was returned.

plan 10;

sub id($v) { $v }

{
    my $h = {a => id("w")};
    lives-ok { $h<a> = 1 }, 'hash composer element is writable';
    is $h<a>, 1, 'hash composer element was assigned';
}
{
    my $h = %(a => id("w"));
    $h<a> = 2;
    is $h<a>, 2, '%(...) element is writable';
}
{
    my $h = (a => id("w"),).Hash;
    $h<a> = 3;
    is $h<a>, 3, 'List.Hash element is writable';
}
{
    my $h = <a>.map({ $_ => id("w") }).Hash;
    $h<a> = 4;
    is $h<a>, 4, 'Seq.Hash element is writable';
}
{
    my $h = ("a", id("w")).Hash;
    $h<a> = 5;
    is $h<a>, 5, 'Hash from a flat key/value list is writable';
}
{
    my $a = [id("w")];
    lives-ok { $a[0] = 6 }, 'array composer element is writable';
    is $a[0], 6, 'array composer element was assigned';
}

# The MCP::Client shape: a recursive copy passed through a pointy block's
# array parameter, then mutated.
{
    my sub pc($v) {
        return $v.Hash.map({ $_.key => pc($_.value) }).Hash if $v ~~ Associative;
        $v
    }
    my @c = ({tool => "w"},).map({ pc($_) }).List;
    my @s;
    my &f = -> @gr { @s.push(@gr) };
    f(@c.List);
    lives-ok { @s[0][0]<tool> = "v" }, 'nested copy is writable';
    is @s[0][0]<tool>, "v", 'nested copy was assigned';
}

my &zz;
