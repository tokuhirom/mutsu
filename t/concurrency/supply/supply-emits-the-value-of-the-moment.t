use v6;
use Test;

# `emit $r` in a supply block emits what `$r` holds then; assigning to `$r`
# afterwards changes nothing for a stage that delivers it later.

plan 3;

{
    my $source = Supplier.new;
    my $parser = supply {
        my $request;
        sub fresh { $request = [] }
        fresh;
        whenever $source.Supply -> $x { $request.push($x); emit $request; fresh }
    }
    my @got;
    my $all = Promise.new;
    $parser.schedule-on($*SCHEDULER).tap(-> $value {
        @got.push: $value.raku;
        $all.keep if @got == 2;
    });
    start { $source.emit(1); $source.emit(2) }
    await Promise.anyof($all, Promise.in(20));
    is @got.join(' '), '$[1] $[2]', 'schedule-on delivers the value of the time of the emit';
}

{
    my $r = 1;
    my $supply = supply { emit $r; $r = 7; emit $r; $r = 8 };
    is-deeply $supply.list.List, (1, 7), 'so does .list';
}

{
    my $r = 1;
    my @got;
    my $supply = supply { emit $r; $r = 7; emit $r; $r = 8 };
    $supply.tail(2).tap({ @got.push: $_ });
    is-deeply @got, [1, 7], 'so does .tail';
}
