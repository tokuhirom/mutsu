# The benchmark dashboard shows its last-updated time in both JST and UTC

`bench-trend.html` stamps the time of the newest bench-data row. It was always
printed in UTC only; it now shows JST (Asia/Tokyo) and UTC together, the
current language's zone first: `updated 2026-11-29 00:13 UTC (09:13 JST)` in
English, which still matches the bench-data rows verbatim, and
`更新 2026-11-29 09:13 JST (00:13 UTC)` in Japanese. The bracketed time carries
its own date only when it falls on another day. The stamp follows the language
switch without a reload, and the viewer's local time stays available as a
tooltip. The site e2e suite pins both renderings.
