use v6;
use Test;

# A type object as a `[ ]` subscript (#24658).

plan 14;

my $k;
my @a = 1, 2;

sub refused(&code, $spelled, $what) {
    my $message = '';
    { code(); CATCH { default { $message = .message } } }
    is $message.lines[0],
        "Unable to call postcircumfix {$spelled}[ (Any) ] with a type object", $what;
}

refused { @a[$k] },          '@a', 'a read';
refused { @a[$k] = 3 },      '@a', 'a store';
refused { @a[$k]++ },        '@a', 'an increment';
refused { @a[$k]:p },        '@a', 'an adverb';
my $r := @a;
refused { $r[$k] },          '@a', 'a bound variable, read';
refused { $r[$k] = 1 },      '@a', 'a bound variable, store';
is-deeply @a, [1, 2], 'none of them wrote';

# In a slice it numifies.
{
    my $warned = 0;
    CONTROL { when CX::Warn { $warned++; .resume } }
    is-deeply @a[$k, 1], (1, 2), 'a slice takes it as 0';
    ok $warned, 'with a warning';
}

# A type takes its arguments as they are.
{
    my role R[$x, $y] { method names { "{$x.^name} {$y.^name}" } }
    is R[Int, Str].new.names, 'Int Str', 'type objects as role arguments';
    my @types = Str, Any;
    is R[|@types].new.names, 'Str Any', 'also from a list';
}

# `Nil` as a `{ }` subscript is the empty string, not a zen slice.
{
    my %h = a => 1;
    quietly {
        is-deeply %h{Nil}, Any, '%h{Nil} is a missing key';
        %h{''} = 5;
        is %h{Nil}, 5, 'or the entry of the empty string';
    }
    my %o{Any};
    %o{Nil} = 4;
    is-deeply (%o{Nil}, %o{Nil}:delete, %o.elems), (4, 4, 0), 'an object hash keeps Nil as the key';
}
