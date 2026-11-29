use Test;

plan 16;

{
    my %h = a => 1, b => 2;
    $_++ for %h.values;
    my \removed = %h<a>:delete;
    is removed.VAR.^name, 'Int', 'delete reads through a promoted hash element cell';
    is removed, 2, 'delete preserves the promoted element value';
}

{
    my %h;
    my $source = 5;
    %h<b> := $source;
    my \removed = %h<b>:delete;
    is removed.VAR.^name, 'Int', 'delete reads through a bound element cell';
    removed = 7 if removed.VAR.^name eq 'Scalar';
    is $source, 5, 'deleted result cannot write through to the former binding';
    nok %h<b>:exists, 'bound entry is removed';
}

{
    my %h is default(9);
    my $source = 5;
    %h<b> := $source;
    is (%h<b>:delete).VAR.^name, 'Int', 'general hash delete reads through the cell';
}

{
    my %h;
    my $source = 5;
    %h<b> := $source;
    my $holder = %h;
    is ($holder<b>:delete).VAR.^name, 'Int', 'expression hash delete returns a value';
}

{
    my %h;
    my $source = 5;
    %h<b> := $source;
    is (%h<b c>:delete)[0].VAR.^name, 'Int', 'slice hash delete returns values';
}

{
    my %h;
    my $source = 5;
    %h<b> := $source;
    is (%h{*}:delete)[0].VAR.^name, 'Int', 'whole hash delete returns values';
}

{
    my %h;
    my $source = 5;
    %h<b> := $source;
    is (%h<b>:v:delete).VAR.^name, 'Int', ':v:delete returns a value';
}

{
    my %h;
    my $source = 5;
    %h<b> := $source;
    is (%h<b>:p:delete).value.VAR.^name, 'Int', ':p:delete snapshots the value';
}

{
    my %h;
    my $source = 5;
    %h<b> := $source;
    is (%h<b>:kv:delete)[1].VAR.^name, 'Int', ':kv:delete snapshots the value';
}

{
    my %h;
    my $source = 5;
    %h<b> := $source;
    is (%h<b>:p).value.VAR.^name, 'Scalar', ':p without delete keeps its live element';
}

{
    my @a;
    my $source = 5;
    @a[0] := $source;
    my \removed = @a[0]:delete;
    is removed.VAR.^name, 'Scalar', 'array delete retains its element container';
    removed = 7;
    is $source, 7, 'array delete result still writes through its binding';
}

{
    my %h = a => 1;
    is %h<a>:delete, 1, 'plain hash delete still returns the removed value';
}
