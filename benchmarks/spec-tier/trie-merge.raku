# ADR-22739 S0 fixture: the method shapes of a frequency trie's merge as
# ML::TriesWithFrequencies runs them (#21074, Trie-creation). Written for this fixture in
# the same shapes: a role with native `str`/`num` attributes and a typed hash of children,
# setters that return self, a multi method with a typed positional pair and a named
# Bool, typed `my` variables, `:exists` checks and element stores through an accessor.
# It measures interpreted method bodies, not one operation; run it 1-2 s on a release build.
#
#   mutsu benchmarks/spec-tier/trie-merge.raku [N]

role Trieish {
    has str $.key;
    has num $.value;
    has Trieish %.children;

    method setKey($k) { $!key = $k; self }
    method setValue($v) { $!value = $v; self }
    method setChildren(%ch) { %!children = %ch; self }
}

class Trie does Trieish {
    method clone(--> Trie) {
        Trie.new(
            key => self.key,
            value => self.value,
            children => self.children.map({ $_.key => $_.value.clone }))
    }

    method make(@chars, Num :$value = 1e0 --> Trie) {
        my Trie $res = Trie.new(key => @chars[*-1], :$value);
        for @chars[^(*-1)].reverse -> $c {
            my %children = $res.key => $res;
            $res = Trie.new(key => $c, :$value, :%children);
        }
        my Trie $root = Trie.new(key => 'ROOT', :$value);
        $root.children.push: ($res.key => $res);
        $root
    }

    proto method merge(|) {*}
    multi method merge(Trie $tr1, Trie $tr2, Bool :$merge-clones = True --> Trie) {
        my Trie $res = Trie.new;
        if not so $tr1 {
            return $tr2;
        } elsif not so $tr2 {
            return $tr1;
        } elsif $tr1.key eq $tr2.key {
            if not so $tr1.children {
                return $merge-clones
                    ?? $tr2.clone.setValue($tr1.value + $tr2.value)
                    !! $tr2.setValue($tr1.value + $tr2.value);
            } elsif not so $tr2.children {
                return $merge-clones
                    ?? $tr1.clone.setValue($tr1.value + $tr2.value)
                    !! $tr1.setValue($tr1.value + $tr2.value);
            }
            $res.setKey($tr1.key);
            $res.setValue($tr1.value + $tr2.value);
            my ($small, $big) = $tr1.children.elems < $tr2.children.elems
                ?? ($tr1, $tr2) !! ($tr2, $tr1);
            $res.setChildren($big.children);
            for $small.children.keys -> $key {
                if $res.children{$key}:!exists {
                    $res.children.push: $small.children{$key}:p;
                } else {
                    $res.children{$key} = self.merge($small.children{$key}, $res.children{$key}, :$merge-clones);
                }
            }
            return $res;
        }
        die "keys differ: {$tr1.key} vs {$tr2.key}";
    }
}

sub count-nodes(Trie $t) {
    1 + [+] $t.children.values.map({ count-nodes($_) })
}

sub workload(Int $n) {
    # Deterministic pseudo-words over a 6-letter alphabet, 3-8 letters long.
    my @letters = <a b c d e f>;
    my $x = 11;
    my $tr = Trie.make(['x']);
    for ^$n {
        $x = ($x * 1103515245 + 12345) % 2147483648;
        my $len = 3 + $x % 6;
        my @w;
        my $y = $x;
        for ^$len {
            @w.push: @letters[$y % 6];
            $y = $y div 6;
        }
        $tr = $tr.merge($tr, $tr.make(@w));
    }
    "nodes={count-nodes($tr)} root-value={$tr.value}";
}

my $n = (@*ARGS[0] // 5000).Int;
my $warm = %*ENV<BENCH_DET> ?? 0 !! 2;
workload($n) for ^$warm;
my $t0 = now;
my $result = workload($n);
say "bench-section-seconds: {now - $t0}";
say $result;
