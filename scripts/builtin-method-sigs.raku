#!/usr/bin/env raku
# Regenerates crates/mutsu-core/src/rakudo_data/builtin_method_sigs.tsv: the candidate signatures of
# every multi method of rakudo's core types, as `X::Multi::NoMatch` lists them
# ("Cannot resolve caller skip(Seq:D: Int:D, Int:D, Int:D); none of these
# signatures match:" followed by one signature per line).
#
#   raku scripts/builtin-method-sigs.raku > crates/mutsu-core/src/rakudo_data/builtin_method_sigs.tsv
#
# One row per candidate: `Type<TAB>method<TAB>signature`, in the order the
# dispatcher tries them. Every multi is listed, a one-candidate multi too (it
# still raises `X::Multi::NoMatch`). A method a type declares as an only method
# gets one `Type<TAB>method<TAB>-` row: it hides an ancestor's multi of the same
# name, and a bind failure on it is "Too many positionals passed", not NoMatch.
# A multi whose proto binds a bounded number of positionals (`proto method
# chars(*%)`) first gets a `Type<TAB>method<TAB>#<arity>-<count>` row (both
# counting the invocant): a call with more positionals than that fails the
# proto's own bind ("Too many positionals passed"), before any candidate.
# Each method also gets one `Type<TAB>method<TAB>=<package> <signature>` row (`~` in
# place of `=` for an only method): what `Type.^lookup("method")` answers for
# `.package` and `.signature` (the proto's for a multi). An NQP routine has neither
# and gets none. The nested types mutsu implements get these rows alone.
my %seen;
my %groups;
my %objects;

sub object-row(Mu $m) {
    my $row = try "{$m.package.^name} {$m.signature.gist}";
    return Nil if !$row || $row.contains("\n");
    ($m.?is_dispatcher ?? '=' !! '~') ~ $row
}

sub candidate-rows($tn, Mu $m) {
    my $proto = $m.signature;
    %groups{$tn}{$m.name}.push("#{$proto.arity}-{$proto.count}")
        if $proto.count != Inf && !%groups{$tn}{$m.name};
    my %once;
    for $m.candidates -> $cand {
        my $sig = $cand.signature.gist;
        %groups{$tn}{$m.name}.push($sig) unless %once{$sig}++;
    }
}

for <Backtrace::Frame IO::CatHandle IO::Handle IO::Path IO::Path::Parts IO::Pipe
    IO::Socket::Async IO::Socket::INET IO::Spec::Cygwin IO::Spec::QNX IO::Spec::Unix
    IO::Spec::Win32 IO::Special Lock::Async Lock::ConditionVariable Proc::Async> -> $tn {
    for ::($tn).^methods(:local) -> $m {
        with object-row($m) { %objects{$tn}{$m.name} //= $_ }
        # The multis of a path are called with a wrong count of arguments.
        candidate-rows($tn, $m) if $tn eq 'IO::Path' && $m.?is_dispatcher;
    }
}

for CORE::.keys.sort -> $name {
    # Bound, not assigned: assigning `Nil` would store `Any`, and Nil's own
    # candidates (`Nil.Str`, `Nil.uc`) would never be listed.
    my $t := CORE::{$name};
    next unless $t.HOW ~~ Metamodel::ClassHOW | Metamodel::ParametricRoleHOW
        | Metamodel::ParametricRoleGroupHOW | Metamodel::EnumHOW;
    my $tn = $t.^name;
    next if $tn.contains(any('<', '[', '::', '(')) || %seen{$tn}++;
    # A role's own method table holds its protos without their candidates;
    # the pun composes them (`Buf.allocate` lists Blob's and Buf's).
    # A role with stubbed methods cannot be punned (`Awaitable`): skip it.
    my $mt := $t;
    if $t.HOW ~~ Metamodel::ParametricRoleHOW | Metamodel::ParametricRoleGroupHOW {
        $mt := try $t.^pun;
        next if $!;
    }
    for $mt.^methods(:local) -> $m {
        # A CORE sub mixed into (`Sub+{is-pure}`) is no type a program names.
        with object-row($m) { %objects{$tn}{$m.name} //= $_ unless $tn.contains('+{') }
        unless $m.?is_dispatcher {
            %groups{$tn}{$m.name} = ['-'] unless %groups{$tn}{$m.name};
            next;
        }
        # An only method and a multi of the same name: the multi answers.
        %groups{$tn}{$m.name} = [] if %groups{$tn}{$m.name} eqv ['-'];
        candidate-rows($tn, $m);
    }
}
# Sorted by type and method so a regeneration diffs cleanly; the candidates of
# one method keep the dispatcher's order.
for (%groups.keys (|) %objects.keys).keys.sort -> $tn {
    for (%groups{$tn}.keys (|) %objects{$tn}.keys).keys.sort -> $mn {
        say "$tn\t$mn\t$_" with %objects{$tn}{$mn};
        say "$tn\t$mn\t$_" for |(%groups{$tn}{$mn} // ());
    }
}
