use v6;
use Test;

# A warning about an undefined key names the variable it was read from, also
# with a subscript adverb and in a slice.

plan 18;

my %h;
my $k;
my Int $int;

sub warned(&code) {
    my @said;
    code();
    CONTROL {
        when CX::Warn {
            @said.push: .message.lines[0].substr('Use of uninitialized value '.chars);
            .resume;
        }
    }
    @said;
}

my $named = '$k of type Any in string context.';
is-deeply warned({ %h{$k}:p }), [$named], ':p';
is-deeply warned({ %h{$k}:k }), [$named], ':k';
is-deeply warned({ %h{$k}:kv }), [$named], ':kv';
is-deeply warned({ %h{$k}:v }), [$named], ':v';
is-deeply warned({ %h{$k}:exists }), [$named], ':exists';
is-deeply warned({ %h{$k}:delete:kv }), [$named], ':delete:kv';
is-deeply warned({ %h{$int}:p }), ['$int of type Int in string context.'], 'a typed variable';
is-deeply warned({ %h{Int}:p }), ['of type Int in string context.'], 'a type object has no name';

is-deeply warned({ %h{$k, 'a'}:p }), [$named], 'a slice with :p';
is-deeply warned({ %h{$k, 'a'}:k }), [$named], 'a slice with :k';
is-deeply warned({ %h{$k, 'a'}:!k }), [], 'a slice with :!k';
is-deeply warned({ %h{$k, 'a'}:exists }), [$named], 'a slice with :exists';
is-deeply warned({ %h{$k, 'a'}:delete }), [$named], 'a slice with :delete';

my %full = '' => 1;
is-deeply warned({ %full{$k}:k }), [$named], 'an entry that is there: :k looks once';
is-deeply warned({ %full{$k}:p }), [$named, $named], ':p looks twice';

# `.Failure` records the frame that calls it.
sub made { X::AdHoc.new(payload => 'boo').Failure }
{
    made().throw;
    CATCH { default { like .gist, /'in sub made'/, 'the routine that made the Failure' } }
}
{
    Failure.new('boo').throw;
    CATCH { default { unlike .gist, /'in sub'/, 'Failure.new outside of a routine' } }
}
is made().exception.message, 'boo', 'the exception is kept';
