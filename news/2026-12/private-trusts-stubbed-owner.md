# A stubbed class's `trusts` is honoured by an earlier caller

When a class was stubbed (`my class Trusting { ... }`) before another class
whose methods call its private methods (`$t!Trusting::secret`), the caller's
registration judged the call against the stub, which has no `trusts` yet, and
refused it: "Cannot call private method 'secret' on package Trusting because it
does not trust Friend" even though the completed class says `trusts Friend`.
The registration check now leaves a call into a still-stubbed owner to the
run-time check, which sees the completed class (#21511).
