use Test;

# The container of an attribute bound to a `Proxy` is the Proxy. Asking an
# `is rw` accessor for its container must not put a plain Scalar around it, or
# later assignments no longer run `STORE` (#24209).

plan 11;

class Bound {
    has @.stored;
    has $!value = 0;
    has $.attr is rw;
    method value { $!value }
    method store($new) { @!stored.push($new); $!value = $new }
    submethod TWEAK {
        my $self = self;
        $!attr := Proxy.new(
            FETCH => -> $ { $self.value },
            STORE => -> $, $new { $self.store($new) });
    }
}

{
    my $obj = Bound.new;
    ({ $obj.attr = 1 })();
    $obj.attr = 2;
    is-deeply $obj.stored, [1, 2], 'an assignment that ends a block';
    is $obj.attr, 2, '... and the accessor reads what STORE kept';
}
{
    my $obj = Bound.new;
    sub assign { $obj.attr = 1 }
    assign;
    assign;
    $obj.attr = 2;
    is-deeply $obj.stored, [1, 1, 2], 'an assignment that ends a sub';
}
{
    my $obj = Bound.new;
    my $result = ({ $obj.attr = 1 })();
    $obj.attr = 5;
    is $result, 1, 'the result of the block is a value once it is assigned';
}
{
    my $obj = Bound.new;
    ({ $obj.attr = 1 })() = 7;
    is-deeply $obj.stored, [1, 7], 'an assignment to the result of the block';
}
{
    my $obj = Bound.new;
    my $alias := $obj.attr;
    $alias = 5;
    $obj.attr = 6;
    is-deeply $obj.stored, [5, 6], 'an alias of the accessor';
    is $alias, 6, '... reads through the Proxy';
}
{
    my $obj = Bound.new;
    sub set($target is rw) { $target = 4 }
    set($obj.attr);
    $obj.attr = 5;
    is-deeply $obj.stored, [4, 5], 'an `is rw` parameter';
}
{
    my $obj = Bound.new;
    sub through is rw { $obj.attr }
    through() = 8;
    $obj.attr = 9;
    is-deeply $obj.stored, [8, 9], 'the tail of an `is rw` routine';
}
{
    class Plain { has Int $.attr is rw }
    my $obj = Plain.new;
    my $result := ({ $obj.attr = 1 })();
    $result = 2;
    is $obj.attr, 2, 'a plain attribute still answers its own container';
    throws-like { $obj.attr = 'a' }, X::TypeCheck::Assignment, '... with its type';
}
