use Test;

# A class whose only candidates for a `Mu` method are `:D` multis still
# answers that method on its type object: the call none of its candidates
# accepts reaches `Mu`'s (#21583; Duo, Hash::MultiValue, JsonC).

plan 9;

class Duo { has $.k; multi method perl(::?CLASS:D:) { "duo($!k)" } }
is Duo.perl, 'Duo', '.perl on the type object reaches Mu.perl';
is Duo.raku, 'Duo', '.raku on the type object is unaffected';
is Duo.new(k => 1).perl, 'duo(1)', 'an instance still takes the user candidate';
is [Duo].raku, '[Duo]', 'the type object inside a container renders through Mu';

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
