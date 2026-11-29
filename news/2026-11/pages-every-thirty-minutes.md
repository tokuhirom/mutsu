# The site deploys every thirty minutes

The scheduled GitHub Pages deploy now runs twice an hour (`17,47 * * * *`)
instead of every two hours, so the landing page's roast figure, the benchmark
trend and the other generated pages lag `main` by at most about thirty
minutes. A deploy is two short jobs that compile nothing (the playground still
runs the last released npm package), so the extra runs barely touch the
runner budget ADR-11581 protects; the decision is recorded as an amendment to
that ADR.
