use v6;
use Test;

# `my $x := %h<k>` / `my $x := @a[i]` binds the name to the element's own
# container. In a compiled loop body the whole statement runs as one fused
# step (#17874); every observable of the general bind must hold.

plan 14;

sub hot-hash() {
    my %h = a => 0, b => 10;
    for ^2000 {
        my $t := %h<a>;
        $t++;
    }
    is %h<a>, 2000, 'every hot iteration wrote the element through the alias';
    my @seen;
    for ^3 {
        my $e := %h<b>;
        $e++;
        @seen.push: $e;
    }
    is-deeply @seen, [11, 12, 13], 'the alias reads the element it wrote';
}
hot-hash();

sub hot-array() {
    my @a = 5, 6, 7;
    for ^1000 {
        my $t := @a[1];
        $t = $t + 1;
    }
    is @a[1], 1006, 'an array element alias writes through in a hot loop';
    is @a.elems, 3, 'the array keeps its length';
}
hot-array();

sub shared-container() {
    my %h = a => 1;
    my $last;
    for ^1000 {
        my $t := %h<a>;
        $last := $t;
    }
    %h<a> = 42;
    is $last, 42, 'a write to the element is seen through the alias';
    $last = 7;
    is %h<a>, 7, 'a write through the alias reaches the element';
    is $last.VAR.name, '%h', ".VAR.name names the aggregate, as in rakudo";
}
shared-container();

sub missing-key() {
    my %h;
    for ^1000 {
        my $t := %h<new>;
        $t = 1 if $_ == 999;
    }
    is-deeply %h.keys.List, ('new',), 'a bind to a missing key vivifies only on write';
    is %h<new>, 1, 'and the write lands in the hash';
}
missing-key();

sub nil-default() {
    my %h = a => 1;
    my $t;
    for ^1000 { $t := %h<a> }
    $t = Nil;
    is %h<a>.raku, 'Any', 'Nil through the alias resets the element';
}
nil-default();

sub typed-hash() {
    my Int %h = x => 1;
    my $ok = 0;
    for ^1000 {
        my $u := %h<x>;
        $u = $_;
        $ok++;
    }
    is $ok, 1000, 'a typed hash element takes values of its type';
    my $u := %h<x>;
    throws-like { $u = 'str' }, X::TypeCheck::Assignment, 'and refuses others through the alias';
}
typed-hash();

sub out-of-range() {
    my @a = 1, 2;
    for ^1000 {
        my $t := @a[5];
        $t = 9 if $_ == 999;
    }
    is @a.elems, 6, 'a bind past the end vivifies on write';
    is @a[5], 9, 'and the element holds the value';
}
out-of-range();
