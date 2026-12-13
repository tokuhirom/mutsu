use Test;

# A class whose only candidates for a `Mu` method are `:D` multis still
# answers that method on its type object: the call none of its candidates
# accepts reaches `Mu`'s (#21583). `perl` is #21592's.

plan 5;

class Sx { multi method Str(Sx:D:) { 'str' } }
{
    CONTROL { when CX::Warn { .resume } }
    is Sx.Str, '', '.Str on the type object reaches Mu.Str';
}
is Sx.new.Str, 'str', 'an instance still takes the user Str';

class Nx { multi method Numeric(Nx:D:) { 42 } ; multi method Int(Nx:D:) { 7 } }
{
    CONTROL { when CX::Warn { .resume } }
    is Nx.Numeric, 0, '.Numeric on the type object reaches Mu.Numeric';
    is Nx.Int, 0, '.Int on the type object reaches Mu.Int';
}
is Nx.new.Int, 7, 'an instance still takes the user Int';
