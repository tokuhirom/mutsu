# A role type object's `.can` finds its attribute accessors

`R.can('request')` on a role that declares `has $.request` answered nothing,
though rakudo answers it as the role's pun would. The role's public
attributes now count, so their accessors are found like its methods.
WebService::FootballData checks its role this way (#21680).
