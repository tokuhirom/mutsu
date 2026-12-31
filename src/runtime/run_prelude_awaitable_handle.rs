//! The core `Awaitable::Handle` role, as real Raku source (ADR-15519).
//!
//! Rakudo's `await` protocol: an `Awaitable` hands out a handle from
//! `get-await-handle`, and a class composing the role carries the settled
//! state (`already`, `success`, `result`, `cause`), builds an already-settled
//! handle through two factories and must implement `subscribe-awaiter`. A
//! composing class that omits `subscribe-awaiter` fails to compile, as in
//! rakudo. This slice registers the role itself; making `await` consume it is
//! the ADR's second unit.

use super::source_code_text::CodeText;
use super::*;

/// Measured on rakudo 2026.09: `Awaitable::Handle.^attributes` is
/// `$!already $!success $!result $!cause`, `^methods(:local)` is
/// `already-success already-failure subscribe-awaiter`, and the factories
/// build an instance of the invocant's class (`already-failure` leaves the
/// result an untouched `Mu`).
const AWAITABLE_HANDLE_ROLE_PRELUDE: &str = r#"
role GLOBAL::Awaitable::Handle {
    has Bool $.already;
    has Bool $.success;
    has Mu $.result;
    has Exception $.cause;
    method already-success(::?CLASS:U: Mu \result) {
        self.new(:already, :success, :result(result))
    }
    method already-failure(::?CLASS:U: Mu \cause) {
        self.new(:already, :!success, :cause(cause))
    }
    method subscribe-awaiter(&subscriber) {...}
}
# What `react` hands to `$*AWAITER` (src/core.d/await.rakumod): the block runs
# when the awaiter awaits the awaitable or subscribes to its handle, and not
# before.
class GLOBAL::Rakudo::Internals::ReactAwaitHandle does Awaitable::Handle {
    has &!react-block;
    method not-ready(::?CLASS:U: &react-block) {
        self.new(:!already)!set-block(&react-block)
    }
    method !set-block(&react-block) { &!react-block = &react-block; self }
    method subscribe-awaiter(&subscriber) {
        Supply.on-demand(&!react-block).tap(
            { warn "Useless use of emit in react" },
            done => { subscriber(True, Nil) },
            quit => -> $cause { subscriber(False, $cause) },
        );
        Nil
    }
}
class GLOBAL::Rakudo::Internals::ReactAwaitable does Awaitable {
    has &!react-block;
    method set-block(&react-block) { &!react-block = &react-block; self }
    method get-await-handle() {
        Rakudo::Internals::ReactAwaitHandle.not-ready(&!react-block)
    }
}
# `await` turns a handle into a Promise and waits on that, so a settled
# handle, a pending one and a failed one all go through the one Promise
# settlement and `X::Await::Died` path.
module MUTSU_AWAIT {
    our sub handle-promise(Mu \handle) {
        my $promise = Promise.new;
        my $vow = $promise.vow;
        if handle.already {
            handle.success ?? $vow.keep(handle.result) !! $vow.break(handle.cause);
        }
        else {
            handle.subscribe-awaiter(-> $success, $result {
                $success ?? $vow.keep($result) !! $vow.break($result);
            });
        }
        $promise
    }
    # The handle `Promise.get-await-handle`, `Channel.get-await-handle` and
    # `Supply.get-await-handle` return (ADR-15519 unit 3): a settled source becomes an already-settled
    # handle, a pending one a handle whose `subscribe-awaiter` waits on the
    # source's own settlement.
    class PromiseHandle does Awaitable::Handle {
        has $!promise;
        method set-promise($p) { $!promise = $p; self }
        method subscribe-awaiter(&subscriber) {
            $!promise.then(-> $p {
                my $kept = $p.status ~~ Kept;
                subscriber($kept, $kept ?? $p.result !! $p.cause);
            });
            Nil
        }
    }
    our sub promise-handle(Mu \promise) {
        given promise.status {
            when Kept { PromiseHandle.already-success(promise.result) }
            when Broken { PromiseHandle.already-failure(promise.cause) }
            default { PromiseHandle.new(:!already).set-promise(promise) }
        }
    }
    class ChannelHandle does Awaitable::Handle {
        has $!channel;
        method set-channel($c) { $!channel = $c; self }
        method subscribe-awaiter(&subscriber) {
            my $ch = $!channel;
            start { $ch.receive }.then(-> $p {
                my $kept = $p.status ~~ Kept;
                subscriber($kept, $kept ?? $p.result !! $p.cause);
            });
            Nil
        }
    }
    our sub channel-handle(Mu \channel) {
        my $value := channel.poll;
        return ChannelHandle.already-success($value) unless $value ~~ Nil;
        return ChannelHandle.already-failure(X::Channel::ReceiveOnClosed.new(:channel(channel)))
            if channel.closed.status ~~ Kept;
        ChannelHandle.new(:!already).set-channel(channel)
    }
    # `Supply.get-await-handle`: never settled up front; `subscribe-awaiter`
    # taps the supply and settles with its last value (`Nil` for none) when it
    # is done, or with the exception it quits with -- what `await $supply`
    # yields.
    class SupplyHandle does Awaitable::Handle {
        has $!supply;
        method set-supply($s) { $!supply = $s; self }
        method subscribe-awaiter(&subscriber) {
            my $last is default(Nil);
            $!supply.tap(
                -> \value { $last = value },
                done => { subscriber(True, $last) },
                quit => -> $cause { subscriber(False, $cause) },
            );
            Nil
        }
    }
    our sub supply-handle(Mu \supply) {
        SupplyHandle.new(:!already).set-supply(supply)
    }
    our sub react-awaitable(&react-block) {
        Rakudo::Internals::ReactAwaitable.new.set-block(&react-block)
    }
}
"#;


/// Prepend [`AWAITABLE_HANDLE_ROLE_PRELUDE`] to a unit that mentions
/// `Awaitable::Handle`, unless it declares its own. Injected for modules
/// too: the unit that composes the role is usually a module the program
/// only loads.
// Cost: O(n), n = source bytes (one substring search when absent).
pub(super) fn inject_awaitable_handle_prelude(source: &CodeText<'_>, stmts: &mut Vec<Stmt>) {
    // A unit that names `$*AWAITER` may bind an awaiter, which `react` then
    // hands an `Awaitable` of this prelude.
    if !(source.contains("Awaitable::Handle") || source.contains("get-await-handle") || source.contains("AWAITER"))
        || source.contains("role Awaitable::Handle") {
        return;
    }
    use std::sync::OnceLock;
    static HANDLE_STMTS: OnceLock<Vec<Stmt>> = OnceLock::new();
    let prelude = HANDLE_STMTS.get_or_init(|| {
        crate::runtime::prelude_source::parse_prelude_source(AWAITABLE_HANDLE_ROLE_PRELUDE)
            .map(|(s, _)| s)
            .unwrap_or_default()
    });
    if prelude.is_empty() {
        return;
    }
    let mut combined = prelude.clone();
    combined.append(stmts);
    *stmts = combined;
}
