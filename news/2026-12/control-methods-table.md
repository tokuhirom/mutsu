# The exception control rows name their own methods

`Exception`'s and `Failure`'s control methods (`throw`, `rethrow`, `die`, `fail`, `resume`, `Failure`) were guarded by a hand-kept list of their names, which had to be kept in step with the method-table rows by a unit test. The entry now asks the control rows themselves (ADR-11276 §9.232).
