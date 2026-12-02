unit module NeedTypeExport;

# `need NeedTypeExport` imports nothing: these are reachable only qualified.
class Plain is export { method who { 'plain' } }
class Tagged is export(:extra) { method who { 'tagged' } }
