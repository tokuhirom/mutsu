use Test;

# `sub ::` declares a routine without a name; traits may follow. (Each is in a
# block of its own: two in one scope redeclare the empty name.)

plan 9;

{
    my &hidden = sub :: is hidden-from-backtrace { @_.elems };
    is hidden(1, 2), 2, 'a trait after the empty name leaves the implicit @_';
    is &hidden.name, '', 'the routine has no name';
}
{
    my &plain = sub :: { 7 };
    is plain(), 7, 'no trait';
}
{
    my &typed = sub :: returns Int { @*ARGS.elems ?? 'a' !! 7 };
    is typed(), 7, 'a return type';
    is-deeply &typed.returns, Int, '... is kept';
}
{
    my &wrong = sub :: returns Int { 'a' };
    throws-like { wrong() }, X::TypeCheck::Return, '... and checked';
}
{
    my $value = 3;
    my &rw = sub :: is rw { $value };
    rw() = 4;
    is $value, 4, '`is rw` hands out the container';
}
throws-like 'my $a = sub :: is no-such-trait { 7 }', X::Comp::Trait::Unknown,
    'an unknown trait is refused';
throws-like 'my $a = sub :: is rw', X::Syntax::Missing, 'a block is required';
