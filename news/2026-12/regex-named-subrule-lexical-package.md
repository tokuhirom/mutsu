Named subrules now compile their embedded regex code in the rule's defining
package, even when a stored regex from another package calls them during a
match in a third package. An inherited rule keeps its declaration package for
embedded code while nested calls still dispatch through the derived grammar.
This advances ADR-0050 Slice 3 (#11675).
