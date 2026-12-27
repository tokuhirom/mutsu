use v6;
use Test;

# A supply block goes on until every source of it is read (#24975), and what a
# `whenever` body dies of quits the block: its own QUIT phaser is for its source.

plan 28;

sub heard($supply) {
    my @heard;
    $supply.tap({ @heard.push($_) }, done => { @heard.push('done') },
        quit => { @heard.push("quit $_") });
    @heard.join(' ')
}
sub reacted($supply) {
    my @heard;
    react {
        whenever $supply {
            @heard.push($_);
            QUIT { default { @heard.push("quit $_") } }
            LAST { @heard.push('last') }
        }
    }
    @heard.join(' ')
}

my $sync = supply { emit 1; emit 2 };
{
    my $two = supply {
        whenever $sync { emit $_ }
        whenever (5..8).Supply { emit $_ }
    }
    is heard($two), '1 2 5 6 7 8 done', 'the block is done after its second source';
    is $two.list.join(' '), '1 2 5 6 7 8', '.list';
    is $two.wait, 8, '.wait';
    is $two.Channel.list.join(' '), '1 2 5 6 7 8', '.Channel';
    is heard($two.map(* * 2)), '2 4 10 12 14 16 done', '.map';
    is heard($two.sort(-*)), '8 7 6 5 2 1 done', '.sort';
}
{
    my $stops = supply {
        whenever $sync { emit $_ }
        whenever (5..8).Supply { emit $_; done if $_ == 6 }
    }
    is heard($stops), '1 2 5 6 done', 'done in the second body';
    my $phasers = supply {
        whenever $sync { emit $_; LAST { emit 'L' } }
        whenever (5..6).Supply { emit $_; LAST { emit 'M' } }
    }
    is heard($phasers), '1 2 L 5 6 M done', 'the LAST phasers of both';
}
{
    my $supplier = Supplier.new;
    my @heard;
    my $dies = supply {
        whenever $supplier { emit $_ }
        whenever (5..8).Supply { emit $_; die 'x' if $_ == 6 }
    }
    $dies.tap({ @heard.push($_) }, done => { @heard.push('done') },
        quit => { @heard.push("quit $_") });
    $supplier.emit(1);
    $supplier.done;
    is @heard.join(' '), '5 6 quit x', 'a block that died is off its live source';
}
{
    my $dies = supply {
        whenever (5..8).Supply { die 'x'; QUIT { default { emit 'phaser' } } }
    }
    is heard($dies), 'quit x', 'the QUIT phaser does not see what the body dies of';
    is reacted($dies), 'quit x', 'in a react';
    throws-like { await $dies }, X::AdHoc, message => 'x', 'under await';
    my $over = supply {
        whenever $sync { die 'x'; QUIT { default { emit 'phaser' } } }
    }
    is reacted($over), 'quit x', 'over a supply block, in a react';
    throws-like { await $over }, X::AdHoc, message => 'x', 'and under await';
    is reacted(supply { whenever $over { emit $_; QUIT { default { emit 'outer' } } } }),
        'outer last', 'the phaser of the next block does';
}
{
    my $dies = supply { whenever (1, 2).Supply { emit $_; LAST { die 'x' } } }
    is heard($dies), '1 2 quit x', 'a LAST phaser that dies quits the block';
    throws-like { await $dies }, X::AdHoc, message => 'x', 'under await';
}
{
    my $source = (1, 2).Supply.map({ die 'g' if $_ == 2; $_ });
    is heard(supply { whenever $source { emit $_; QUIT { default { die 'other' } } } }),
        '1 quit other', 'what a QUIT phaser throws takes the place of the quit';
    my $unmatched = supply { whenever $source { emit $_; QUIT { when Int { } } } }
    is heard($unmatched), '1 quit g', 'a QUIT phaser that matches nothing';
    throws-like { await $unmatched }, X::AdHoc, message => 'g', 'under await';
    my $block = supply { emit 1; die 'g' }
    throws-like { await supply { whenever $block { emit $_; QUIT { when Int { } } } } },
        X::AdHoc, message => 'g', 'over a supply block';
}
{
    my $one = supply { whenever supply { emit 1 } { emit $_ } }
    is reacted($one), '1 last', 'a react over a block with nothing live in it ends';
    is reacted(supply { whenever $one { emit $_ } }), '1 last', 'one block further';
    is reacted(supply { whenever Supply.from-list(1, 2).map(* + 1) { emit $_ } }),
        '2 3 last', 'and over a derived supply';
}
{
    my $last = supply { whenever $sync { emit $_; LAST { die 'x' } } }
    throws-like { await $last }, X::AdHoc, message => 'x',
        'a LAST phaser that dies over a supply block, under await';
    is reacted($last), '1 2 quit x', 'in a react';
    my @heard;
    dies-ok {
        react {
            whenever $sync { @heard.push($_); LAST { die 'x' }; QUIT { default { @heard.push('Q') } } }
        }
    }, 'and in the react itself';
    is @heard.join(' '), '1 2', 'whose own QUIT phaser does not see it';
}
