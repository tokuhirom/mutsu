use v6;
use Test;
use lib 'roast/packages/Test-Helpers/lib';
use Test::Util;

# A `when`/`default` block that ends a routine yields the routine's value, so
# its last statement is not sunk; the ones before it are. In a sunk topicalizer
# the block's value is dropped like any other.

plan 4;

my $when-value = q:to/CODE/;
    sub f {
        given "a" {
            when "a" { 1 }
            when "b" { 2, "hello" }
        }
    }
    f;
    say "done";
    CODE

my $default-value = q:to/CODE/;
    sub f {
        given "z" {
            when "a" { 1 }
            default  { "unused" }
        }
    }
    f;
    say "done";
    CODE

my $when-prefix = q:to/CODE/;
    sub f {
        given "a" {
            when "a" { "wasted"; 1 }
        }
    }
    f;
    say "done";
    CODE

my $sunk-when = q:to/CODE/;
    given "a" {
        when "a" { 1 }
        default { 2 }
    }
    say "done";
    CODE

is_run $when-value, { out => "done\n", err => '' }, 'a when block value is not sunk';
is_run $default-value, { out => "done\n", err => '' }, 'a default block value is not sunk';
is_run $when-prefix, { out => "done\n", err => / 'constant string "wasted" in sink context' / }, 'a non-final statement in a when block is sunk';
is_run $sunk-when, { out => "done\n", err => / 'integer 1 in sink' .* 'integer 2 in sink' / }, 'the values of a sunk topicalizer are sunk';

# vim: expandtab shiftwidth=4
