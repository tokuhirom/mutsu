use Test;
use NativeCall;

# `with`/`without`/`andthen` ask `.defined` of a Proxy through its FETCH, as
# rakudo decontainerizes the invocant. A NULL slot of a `CArray[Str]` is such
# a Proxy: the P5getprotobyname-style "walk the aliases until undefined" loop
# used to run past the terminating NULL and read garbage addresses (SIGSEGV).

plan 9;

my $store = 1;
sub lv() is rw {
    Proxy.new(
        FETCH => sub ($) { $store },
        STORE => sub ($, $v) { $store = $v },
    )
}

$store = Str;
my $took = 'none';
with lv() -> $m { $took = 'with' } else { $took = 'else' }
is $took, 'else', 'with on a Proxy fetching a type object takes the else branch';

$took = 'none';
without lv() { $took = 'without' }
is $took, 'without', 'without on a Proxy fetching a type object runs its block';

my $hit = False;
lv() andthen $hit = True;
nok $hit, 'andthen on a Proxy fetching a type object short-circuits';

$store = 42;
$took = Nil;
with lv() -> $m { $took = $m }
is $took, 42, 'with on a Proxy fetching a defined value binds the fetched value';

with lv() { $_ = 'stored' }
is $store, 'stored', 'with keeps the Proxy as the topic, so assigning reaches STORE';

my $a = CArray[Str].new('x', 'y', Str);
$took = 'none';
with $a[2] -> $m { $took = 'with' } else { $took = 'else' }
is $took, 'else', 'with on a NULL CArray[Str] slot takes the else branch';

my @seen;
for ^Inf {
    with $a[$_] -> $m { @seen.push($m) }
    else { last }
}
is-deeply @seen, ['x', 'y'], 'walking a CArray[Str] with `with` stops at the NULL slot';

$took = 'none';
with $a[1] -> $m { $took = $m }
is $took, 'y', 'with on a set CArray[Str] slot binds its string';

nok $a[2].defined, '.defined on a NULL CArray[Str] slot is False';
