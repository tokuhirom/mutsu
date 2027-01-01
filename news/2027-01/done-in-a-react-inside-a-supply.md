# A `react` inside a `supply` keeps its `done` and `emit` to itself

```raku
supply {
    whenever $requests {
        react { whenever $answers { done } }
        emit 'answered';
    }
}
```

The first `done` ended the `supply` around the `react`, which then heard no
further request, and a `react` whose block called `done` itself never returned.
There were two reasons. The lowering of a `supply` block rewrote every `done` in
it, those of a `react` written inside it too. And a `whenever` of the `react` was
recorded as one of the `supply` whose code was running, also when the `react` was
in a routine. A running `react` now stands on the stack of running `supply`
blocks as a block of its own.

An `emit` in a `react` warns "Useless use of emit in react", as on rakudo. It
emitted to the `supply` around the `react`. When there was none, it was lost if
written directly in the `react`, and died with "emit without supply or react" in
a `whenever`.

Test: `t/concurrency/supply/supply-done-in-nested-react.t`.
