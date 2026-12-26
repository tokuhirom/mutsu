use v6;
use Test;

# #24769: `Supply.from-list` and `Supply.on-demand` run their producer with a
# CATCH that quits the tap, and the callbacks of the tap run inside it.

plan 13;

my @log;
sub log-of(&code) { @log = (); code(); @log.join(',') }
sub failing { fail 'failed' }

is log-of({ Supply.from-list(1, 2).tap({ @log.push: $_; die 'x' }); @log.push: 'end' }),
    '1,end', 'a tap without a quit handler says nothing';
is log-of({ Supply.from-list(1, 2).tap({ @log.push: $_; die 'x' }, quit => { @log.push: "q $_" }) }),
    '1,q x', 'the quit handler gets the exception';
is log-of({ Supply.from-list(1, 2).tap({ die 'x' }, done => { @log.push: 'done' }) }),
    '', 'and done is not called';
is log-of({ Supply.from-list(1, 2).tap({ @log.push: $_ }, done => { die 'd' }) }),
    '1,2', 'an exception in the done handler';
is log-of({ (1, 2).Supply.tap({ @log.push: $_; die 'x' }) }), '1', '.Supply of a list';
is log-of({ Supply.from-list(1, 2).map({ $_ * 10 }).tap({ @log.push: $_; die 'x' }, quit => { @log.push: "q $_" }) }),
    '10,q x', 'through a map';
is log-of({ Supply.from-list(1).map({ die 'm' }).tap({ @log.push: $_ }, quit => { @log.push: "q $_" }) }),
    'q m', 'an exception in the map itself';
is log-of({ Supply.on-demand({ .emit(1); .done }).tap({ @log.push: $_; die 'x' }, quit => { @log.push: "q $_" }) }),
    '1,q x', 'Supply.on-demand';
is log-of({ Supply.from-list(1, 2).tap({ @log.push: $_; failing() }, quit => { @log.push: "q $_" }) }),
    '1,q failed', 'a Failure the callback ends with is sunk';
isa-ok Supply.from-list(1).tap({ die 'x' }), Tap, '.tap still answers a Tap';
{
    my $caught;
    {
        Supply.from-list(1).tap({ die 'x' });
        CATCH { default { $caught = .message } }
    }
    nok $caught.defined, 'no CATCH around the tap sees it';
}
is log-of({ (supply { emit 1; emit 2 }).tap({ @log.push: $_; die 'x' }); CATCH { default { @log.push: "c {.message}" } } }),
    '1,c x', 'but the exception leaves a tap of a supply block';
dies-ok { react { whenever Supply.from-list(1) { die 'x' } } }, 'and a react dies';
