use v6;
use Test;

# A positional subscript with `*` or `*-1` on a value that is one item, on a
# codepoint string and on path parts (#23190).

plan 32;

{
    my $x = 5;
    $x[*-1] = 6;
    is $x, 6, '$x[*-1] = 6 stores the item';
    throws-like { $x[*-2] = 7 }, X::OutOfRange,
        message => /'Effective index out of range. Is: -1'/, '$x[*-2] is out of range';
    throws-like { $x[1] = 7 }, X::OutOfRange,
        message => /^'Index out of range. Is: 1'/, '$x[1] is out of range';
    is $x, 6, 'neither stored anything';
}

{
    my %h = a => 1;
    %h[*-1] = (b => 2);
    is-deeply %h, %(b => 2), '%h[*-1] of a one-key hash is the hash';
    %h<c> = 3;
    throws-like { %h[*-1] = 5 }, X::OutOfRange,
        message => /'Effective index out of range. Is: 1'/, 'of a two-key hash it is out of range';
    is-deeply %h, %(b => 2, c => 3), 'and the hash is as it was';
}

{
    class One { }
    my $o = One.new;
    ok $o[0] === $o, 'an object is its own item 0';
    ok $o[*-1] === $o, 'and its last item';
    is $o[0]:k, 0, '$o[0]:k';
}

is-deeply "abc".NFC[*], (97, 98, 99), 'NFC[*]';
is "abc".NFC[*-1], 99, 'NFC[*-1]';

{
    my $parts = "/a/b".IO.parts;
    is $parts[*].map(*.key).join(' '), 'volume dirname basename', 'parts[*] lists pairs';
    is $parts[*-1].key, 'volume', 'parts[*-1]: .elems is 1';
    nok $parts[*-2].defined, 'parts[*-2] is Nil';
}

{
    grammar G {
        token TOP { a <b> c <d> }
        token e { <?> }
        method b { push @*SEEN, self.Str; self.e }
        method d { push @*SEEN, ~self; self.e }
    }
    my @*SEEN;
    ok G.parse('ac'), 'a grammar with methods as rules';
    is-deeply @*SEEN, ['a', 'ac'], 'self.Str is the text matched so far';
    grammar H {
        method Str { 'own' }
        token TOP { a <b> }
        token e { <?> }
        method b { push @*SEEN, self.Str; self.e }
    }
    ok H.parse('a'), 'a grammar with a Str of its own';
    is @*SEEN[*-1], 'own', 'which wins';
}

{
    my %h = a => 1;
    dies-ok { %h[0]++ }, '%h[0]++ steps the hash itself, which is no container';
    throws-like { %h[1]++ }, Exception, message => /'Index out of range. Is: 1'/,
        '%h[1]++ is out of range';
    dies-ok { %h[*-1]-- }, '%h[*-1]--';
    is-deeply %h, %(a => 1), 'none of them made a key';
    my $x = 5;
    $x[*-1]++;
    ++$x[0];
    is $x, 7, 'a scalar steps through its only place';
    $x[*-1] += 2;
    is $x, 9, 'and takes a compound assignment there';
    class Next { method succ { 7 } }
    my $n = Next.new;
    $n[0]++;
    is $n, 7, 'an object steps by its succ';
}

{
    class Two { }
    my $o = Two.new;
    throws-like { $o[0]:delete }, Exception, message => 'Can not remove elements from a Two',
        'an object has no elements to remove';
    my %h = a => 1;
    throws-like { %h[0]:delete }, Exception, message => 'Can not remove elements from a Hash',
        'nor has a hash by position';
    throws-like { $o[0, 1]:k }, X::OutOfRange, 'a slice with :k past the item';
    is-deeply ($o[1]:k), (), 'a lone missing index with :k';
    is "abc".NFC[1]:k, 1, 'NFC[1]:k';
    is-deeply ("abc".NFC[1]:p), (1 => 98), 'NFC[1]:p';
}
