use Test;

# ADR-18637 for hashes (#19975): a captured hash shared between threads is read
# lock-free from a snapshot its cell publishes, validated against a version
# every in-place write bumps. These races check that a reader never sees a
# value that was not stored under that key, and that every write is visible
# once it is synchronized, while writers mutate the hash through other paths:
# a key store through a routine parameter (an in-place write that does not go
# through the cell), inserts that grow and rehash the table, deletes of other
# keys. As in concurrent-shared-array-snapshot-read.t, the races are
# unsynchronized: rakudo 2026.11 can crash on them ("stale hashtable
# pointer"), which ADR-12814 allows, so they pin mutsu's own behaviour. The
# read-only and post-`await` values are rakudo's.

plan 11;

sub store-into(%h, $k, $v) { %h{$k} = $v }
sub delete-from(%h, $k) { %h{$k}:delete }

# Read-only sharing: every worker sums the same entries, by Str and Int keys.
{
    my %data = |(^64).map({ "k$_" => $_ }), |(^8).map({ $_ => $_ * 10 });
    my %shared := %data;
    my @sums = await (^4).map: { start {
        my $s = 0;
        for ^20_000 -> $i { $s += %shared{"k{$i +& 63}"} + %shared{$i +& 7} }
        $s
    } };
    is-deeply @sums, [1329488 xx 4], 'workers reading a shared hash agree';
}

# In-place key stores through a parameter race the readers.
{
    my %data = (^16).map({ "k$_" => 0 });
    my %shared := %data;
    my $writer = start {
        for 1..2_000 -> $round { store-into(%shared, "k{$round +& 15}", $round) }
        True
    };
    my @ok = await (^3).map: { start {
        my $ok = True;
        for ^20_000 -> $i {
            my $v = %shared{"k{$i +& 15}"};
            $ok = False unless $v ~~ Int && 0 <= $v <= 2_000 && ($v == 0 || $v +& 15 == $i +& 15);
        }
        $ok
    } };
    await $writer;
    ok all(@ok), 'readers see only values stored under that key';
    is %shared<k15>, 1_999, 'the last store to a key is visible after await';
    is %shared<k0>, 2_000, 'and so is the last store overall';
}

# Growth: inserts rehash the table while readers look up stable keys.
{
    my %data = (^8).map({ "s$_" => $_ });
    my %shared := %data;
    my $writer = start { store-into(%shared, "g$_", $_) for ^1_000; True };
    my @ok = await (^3).map: { start {
        my $ok = True;
        for ^20_000 -> $i {
            my $v = %shared{"s{$i +& 7}"};
            $ok = False unless $v == $i +& 7;
        }
        $ok
    } };
    await $writer;
    ok all(@ok), 'readers of the stable keys are unaffected by growth';
    is %shared.elems, 1_008, 'every insert landed';
    is %shared<g999>, 999, 'and the last inserted entry is visible after await';
}

# Deletes of other keys, and a delete of a read key once synchronized.
{
    my %data = |(^8).map({ "s$_" => $_ }), |(^500).map({ "d$_" => $_ });
    my %shared := %data;
    my $writer = start { delete-from(%shared, "d$_") for ^500; True };
    my @ok = await (^3).map: { start {
        my $ok = True;
        for ^20_000 -> $i {
            $ok = False unless %shared{"s{$i +& 7}"} == $i +& 7;
        }
        $ok
    } };
    await $writer;
    ok all(@ok), 'readers of the kept keys are unaffected by deletes';
    is %shared.elems, 8, 'every delete landed';
    delete-from(%shared, 's3');
    my $after = await start { %shared<s3> };
    is $after.raku, 'Any', 'a key deleted before the reader started reads as missing';
}

# A missing key still answers the hash's default, not a snapshot miss.
{
    my %data is default(42) = a => 1;
    my %shared := %data;
    my @r = await (^2).map: { start { my $x; $x = %shared<b> for ^500; $x } };
    is-deeply @r, [42, 42], 'a missing key answers the is default value';
}
