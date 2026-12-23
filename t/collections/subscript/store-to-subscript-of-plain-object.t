use v6;
use Test;

# An object whose class has no AT-KEY/AT-POS: no key, and index 0 is the
# container that holds the object.

plan 27;

my class Plain { has $.x is rw = 1 }

sub refused(&code, $message, $name) {
    code();
    flunk $name;
    CATCH { default { like .message, $message, $name } }
}

my $no-key = /^ 'Type Plain does not support associative indexing.' /;
my $range = /^ 'Index out of range. Is: ' \d+ ', should be in 0..0' /;

{
    my $o = Plain.new;
    refused { $o<k> = 3 }, $no-key, '<k> = ';
    refused { $o<k l> = 3, 4 }, $no-key, 'a slice of keys';
    refused { $o<k>++ }, /'does not support associative indexing'/, '<k>++';
    refused { $o<k> += 1 }, /'does not support associative indexing'/, '<k> +=';
    refused { $o[1] = 3 }, $range, '[1] =';
    isa-ok $o, Plain, 'the variable holds the object';
    is $o.x, 1, 'as it was';
    $o[0] = 4;
    is $o, 4, '[0] = assigns the variable';
}

{
    my Plain $o .= new;
    dies-ok { $o[0] = 4 }, '[0] = checks the type of the variable';
    isa-ok $o, Plain, 'which keeps its object';
}

{
    my @a = Plain.new, Plain.new;
    refused { @a[0]<k> = 3 }, $no-key, 'an object in an array: <k> =';
    refused { @a[0][1] = 3 }, $range, 'an object in an array: [1] =';
    isa-ok @a[0], Plain, 'the object is still in the array';
    @a[0][0] = 3;
    is @a[0], 3, '[0] = assigns the element';
    isa-ok @a[1], Plain, 'and no other';
    my %h = o => Plain.new;
    refused { %h<o><k> = 3 }, $no-key, 'an object in a hash: <k> =';
    refused { %h<o>[2] = 3 }, $range, 'an object in a hash: [2] =';
    isa-ok %h<o>, Plain, 'the object is still in the hash';
    %h<o>[0] = 3;
    is-deeply %h, {o => 3}, '[0] = assigns the value';
}

{
    my $o = Plain.new;
    $o[0].x = 5;
    is $o.x, 5, 'an attribute of [0] is the attribute of the object';
    my @a = Plain.new,;
    @a[0].x = 6;
    is @a[0].x, 6, 'an attribute of an element';
    @a[0][0].x = 7;
    is @a[0].x, 7, 'an attribute of [0] of an element';
    isa-ok @a[0], Plain, 'which is still in the array';
}

{
    my $path = 'x'.IO;
    refused { $path<k> = 3 }, /'Type IO::Path does not support associative indexing.'/, 'an IO::Path';
    my $now = now;
    refused { $now<k> = 3 }, /'Type Instant does not support associative indexing.'/, 'an Instant';
    my $date = Date.new(2026, 1, 2);
    refused { $date[1] = 3 }, $range, 'a Date';
    $date[0] = 3;
    is $date, 3, '[0] = assigns the variable that held the Date';
}
