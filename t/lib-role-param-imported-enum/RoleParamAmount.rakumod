use RoleParamKind;
unit module RoleParamAmount;

role Amount[ASSET] is export { method kind { 'asset' } }
role Amount[COMMODITY] is export { method kind { 'commodity' } }
