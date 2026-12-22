use Test;

plan 9;

# Reductions over `=~=`, `≅`, `⩵` and the start-exclusive sequence
# operators (#22991).
is-deeply ([=~=] 1, 1), True, '[=~=]';
is-deeply ([=~=] 1, 1, 2), False, '[=~=] chains';
is-deeply ([\=~=] 1, 1, 2).List, (True, True, False), '[\=~=] scans as a chain';
is-deeply ([≅] 1, 1), True, '[≅]';
is-deeply ([⩵] 1, 1), True, '[⩵]';
is-deeply ([^...] 1, 5).List, (2, 3, 4, 5), '[^...]';
is-deeply ([^...^] 1, 5).List, (2, 3, 4), '[^...^]';
is-deeply ([^...] 1).List, (), '[^...] of one waypoint is empty';
is-deeply ([\^...] 1, 3, 5).map(*.List).List, ((), (2, 3), (2, 3, 4, 5)), '[\^...]';
