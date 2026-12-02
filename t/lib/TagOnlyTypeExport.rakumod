unit module TagOnlyTypeExport;
class Tagged is export(:extra) { method who { 'tagged' } }
class Plain is export { method who { 'plain' } }
