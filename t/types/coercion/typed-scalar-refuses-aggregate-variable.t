use Test;

# `$n = $v` and `$n = @a` share the array or hash with the source. The share
# has to ask the declared type of `$n` first.

plan 20;

sub refused(&code, $symbol, $got, $what) {
    code();
    flunk $what;
    CATCH {
        when X::TypeCheck::Assignment {
            ok .symbol eq $symbol && .got === $got, $what;
        }
    }
}

{
    my $v = [3];
    my Int $n;
    refused { $n = $v }, '$n', $v, 'an array in a scalar';
    ok $n === Int, 'the variable keeps its value';
}
{
    my @v = 3, 4;
    my Int $n = 2;
    refused { $n = @v }, '$n', @v, 'an array variable';
    is $n, 2, 'the variable keeps its value';
}
{
    my $v = (3, 4);
    my Int $n;
    refused { $n = $v }, '$n', $v, 'a list';
}
{
    my $v = { :a };
    my %h = :b;
    my Str $n;
    refused { $n = $v }, '$n', $v, 'a hash in a scalar';
    refused { $n = %h }, '$n', %h, 'a hash variable';
}
{
    my $v = [3];
    my Int $n;
    refused { my $w = ($n = $v) }, '$n', $v, 'the assignment as an expression';
}
{
    sub inner($v) { my Int $n; $n = $v }
    my $v = [3];
    refused { inner($v) }, '$n', $v, 'a variable of a routine';
}
{
    my $v = [3];
    refused { for 1 { my Int $n; $n = $v } }, '$n', $v, 'a variable of a block';
}
{
    sub param(Int $n is copy, $v) { $n = $v }
    my $v = [3];
    refused { param(1, $v) }, '$n', $v, 'a parameter that is a copy';
}
{
    class Holder {
        has Int $.x is rw;
        method set($v) { $!x = $v }
    }
    my $v = [3];
    my $o = Holder.new(x => 1);
    refused { $o.set($v) }, '$!x', $v, 'an attribute';
    is $o.x, 1, 'the attribute keeps its value';
}

# A type that accepts the aggregate still shares it.
{
    my $v = [3];
    my Array $n;
    $n = $v;
    $n.push(4);
    is-deeply $v, [3, 4], 'Array shares';
    my Positional $p;
    $p = $v;
    $p.push(5);
    is-deeply $v, [3, 4, 5], 'Positional shares';
}
{
    my $v = { :a(1) };
    my Hash $n;
    $n = $v;
    $n<b> = 2;
    is-deeply $v, { :a(1), :b(2) }, 'Hash shares';
}
{
    my subset Short of Array where *.elems < 2;
    my $v = [3];
    my Short $n;
    $n = $v;
    $n.push(4);
    is-deeply $v, [3, 4], 'a subset that accepts the array shares';
    refused { $n = $v }, '$n', $v, 'and refuses it once it is too long';
}

# A coercion type converts it.
{
    my $v = (3, 4);
    my Int() $n;
    $n = $v;
    is-deeply $n, 2, 'Int() counts the elements';
    my Str() $s = 'a';
    $s = $v;
    is-deeply $s, '3 4', 'Str() makes a string';
}
