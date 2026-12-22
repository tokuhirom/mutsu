# Used by t/modules/import-export/imported-multi-plan-table.t: exports a
# family of the same name as ImpMultiPlan's.
unit module ImpMultiPlanTwin;
multi sub w(Int:D $a) is export { 'twin' }
multi sub w(Str:D $a) is export { 'twin str' }
sub calls-own($a) is export { w($a) }
