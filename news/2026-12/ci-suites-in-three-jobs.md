# CI runs the suites in three jobs

`ci.yml` builds the release binary in `build-release` and runs the suites on it in `test-tap`, `test-ast`
and `test-roast`, side by side. They were one job, `test-suites`, which had grown into its 30-minute limit
on slow runners. The required check is still `test`.
