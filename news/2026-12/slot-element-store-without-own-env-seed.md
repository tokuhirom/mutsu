# Remove the routine-local element store env seed

An element store into a routine's own declared array or hash now uses its
binding slot without first copying the container into a temporary env entry.
This removes the remaining routine-local seeding wrapper from the element
assignment path. Package-block lexicals and other name-resolved targets keep
their separate by-name handling.
