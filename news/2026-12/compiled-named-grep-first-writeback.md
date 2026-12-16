The compiled named-receiver dispatcher now uses the existing `.grep` and
`.first` rows for callbacks on plain Arrays. The rows retain the live source
so that callback writes still reach the elements the matcher sees.
