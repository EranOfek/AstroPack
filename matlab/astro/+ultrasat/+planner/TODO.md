# ULTRASAT Planner - TODO

## LCS plan end date is earlier than the last observation (2026-12-29)

`uplanner.buildLCS1` sets `EndTime = StartTime + days(360)` (`uplanner.m:555`), whatever the schedule covers.

Seen with `+cli/planner_cli_lcs.bat` (start requested 2027-01-13, moved to 2027-01-24):

- plan `end_time`: 2028-01-19
- last observation ends: 2028-01-24
- 6 observations (6 days) fall after the plan end

GUI plans built with `buildLCS1` get the same end date.

Possible fix: set the plan end from the last scheduled observation.

Not checked: how MCS treats observations outside the plan window.
