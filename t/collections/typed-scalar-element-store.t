use Test;

# An element store through a `$` variable that holds a type object makes a new
# Array or Hash and assigns it to the variable, so the variable's own type
# decides whether that is allowed (#23258).

sub refused(&code, Str $message, Str $description) {
    subtest $description => {
        plan 2;
        try code();
        isa-ok $!, X::TypeCheck::Assignment;
        ok $!.message.starts-with($message), "message: $message"
            or diag $!.message;
    }
}

my constant TO-S = 'Type check failed in assignment to $s; expected ';

# The container is checked, not the element.
{
    my Int $s;
    refused { $s[0] = 1 }, TO-S ~ 'Int but got Array ([])', '$s[0] = 1';
    refused { $s<a> = 1 }, TO-S ~ 'Int but got Hash ({})', '$s<a> = 1';
    refused { $s[0, 1] = 1, 2 }, TO-S ~ 'Int but got Array ([])', 'a slice';
    refused { $s<a>++ }, TO-S ~ 'Int but got Hash ({})', '$s<a>++';
    refused { --$s[0] }, TO-S ~ 'Int but got Array ([])', '--$s[0]';
    refused { $s<a> += 1 }, TO-S ~ 'Int but got Hash ({})', '$s<a> += 1';
    refused { $s<a> //= 1 }, TO-S ~ 'Int but got Hash ({})', '$s<a> //= 1';
    refused { $s<a><b> = 1 }, TO-S ~ 'Int but got Hash ({})', '$s<a><b> = 1';
    refused { $s[0]<a> = 1 }, TO-S ~ 'Int but got Array ([])', '$s[0]<a> = 1';
    refused { $s<a><b><c> = 1 }, TO-S ~ 'Int but got Hash ({})', 'three levels';
    refused { $s{'a';'b'} = 1 }, TO-S ~ 'Int but got Hash ({})', "\$s\{'a';'b'} = 1";
    throws-like { $s[0;1] = 1 }, X::Multi::NoMatch, '$s[0;1] = 1';
    refused { $s<a>.push(1) }, TO-S ~ 'Int but got Hash ({})', '$s<a>.push(1)';
    is-deeply $s, Int, 'the variable still holds its type object';
}

# Every kind of declared type.
{
    my Str $s;
    refused { $s<a> = 'x' }, TO-S ~ 'Str but got Hash ({})', 'a value of the declared type';
}
{
    my subset Small of Int where * < 5;
    my Small $s;
    refused { $s[0] = 1 }, TO-S ~ 'Small but got Array ([])', 'a subset';
}
{
    my class K { }
    my K $s;
    refused { $s[0] = K.new }, TO-S ~ 'K but got Array ([])', 'a class';
}
{
    my Array $s;
    refused { $s<a> = 1 }, TO-S ~ 'Array but got Hash', 'an Array variable takes no key';
}

# A type that accepts the container.
{
    my Array[Int] $s;
    $s[0] = 1;
    is-deeply $s, Array[Int].new(1), 'an Array[Int] variable gets an Array[Int]';
    throws-like { $s[1] = 'x' }, X::TypeCheck::Assignment, 'and it checks its elements';
}
{
    my Hash[Int] $s;
    $s<a>++;
    is $s.of.^name, 'Int', 'a Hash[Int] variable gets a Hash[Int]';
    is $s<a>, 1, 'with the stepped element';
}
{
    my subset AnyHash where * ~~ Hash;
    my AnyHash $s;
    $s<a> = 1;
    is-deeply $s, ${ a => 1 }, 'a subset of Hash takes a Hash';
}
{
    my Cool $s;
    $s[1] = 'x';
    is $s[1], 'x', 'Cool takes an Array';
}

# A type object whose element is no place to assign to.
{
    my role R { }
    my R $r;
    throws-like { $r[0] = 1 }, X::Assignment::RO, 'a role';
    my Iterable $i;
    throws-like { $i[0] = 1 }, X::Assignment::RO, 'Iterable';
    my Set $s;
    throws-like { $s<a> = True }, X::Assignment::RO, 'Set';
}

# Parameters.
{
    sub ro($x) { $x[0] = 1 }
    throws-like { ro(Any) }, Exception, 'a read-only parameter',
        message => 'Cannot assign to a readonly variable or a value';
    sub typed(Int $x) { $x[0] = 1 }
    throws-like { typed(Int) }, X::Assignment::RO, 'a typed read-only parameter';
    {
        CATCH { default { isa-ok $_, X::Assignment::RO, 'also in a call by name' } }
        typed(Int);
    }
    sub any(Any $x) { $x[0] = 1 }
    throws-like { any(Int) }, Exception, 'a read-only parameter of type Any',
        message => 'Cannot assign to a readonly variable or a value';
    sub copied(Int $s is copy) { $s[0] = 1 }
    refused { copied(Int) }, TO-S ~ 'Int but got Array ([])', 'an is copy parameter';
    sub free($x is copy) { $x[0] = 1; $x }
    is-deeply free(Any), $[1], 'an untyped is copy parameter takes one';
}

# Attributes.
{
    my class A {
        has Int $.x is rw;
        has Array[Int] $.typed is rw;
        has Int $.fixed;
        method store { $!x[0] = 1 }
        method step { $!x<a>++ }
    }
    my $a = A.new;
    my constant TO-X = 'Type check failed in assignment to $!x; expected Int but got ';
    refused { $a.store }, TO-X ~ 'Array ([])', '$!x[0] = 1';
    refused { $a.step }, TO-X ~ 'Hash ({})', '$!x<a>++';
    refused { $a.x[0] = 1 }, TO-X ~ 'Array ([])', '$a.x[0] = 1';
    refused { $a.x<a> = 1 }, TO-X ~ 'Hash ({})', '$a.x<a> = 1';
    throws-like { $a.fixed[0] = 1 }, X::Assignment::RO, 'an attribute without rw';
    $a.typed[0] = 1;
    is-deeply $a.typed, Array[Int].new(1), 'an Array[Int] attribute gets an Array[Int]';
}

# An index before the start is refused before the container is made.
{
    my Int $s;
    throws-like { $s[*-1] = 1 }, X::OutOfRange, '$s[*-1] = 1';
}

done-testing;
