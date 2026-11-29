# The benchmark dashboard shows its last-updated time in JST in Japanese

`bench-trend.html` stamps the time of the newest bench-data row. It was always
printed in UTC; with the site switched to Japanese it is now printed in JST
(Asia/Tokyo), e.g. `更新 2026-11-29 09:13 JST`, while English keeps
`updated 2026-11-29 00:13 UTC` so it still matches the bench-data rows
verbatim. The stamp follows the language switch without a reload, and the
viewer's local time stays available as a tooltip. The site e2e suite pins both
renderings.
