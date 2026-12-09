# A user `Exception` subclass answers from `Exception`'s rows

`.backtrace` on an instance of a user `class E is Exception` used to be answered by a gate in the user-instance dispatch. That gate compared the method name to `"backtrace"` and read the attribute itself. The call is now a lookup of `Exception`'s method-table row. Any pure `Exception` row now reaches such a subclass, as long as the class does not declare the method itself (ADR-11276 §9.231).
