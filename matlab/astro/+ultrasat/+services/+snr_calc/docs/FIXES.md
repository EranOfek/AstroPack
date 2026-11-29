# SNR Calculator - fixed defects

Date: 29/11/2026. Findings are numbered as in [PLAN.md](PLAN.md).

## Radial distance used the next step (F1) - changes results

- **What:** in the Delphi UniGUI application, both forms passed `ItemIndex + 1`
  to `SendSnr`, and `PrepareSnrJsonText` added 1 again.
- **Effect:** each calculation used the next radial distance (selecting 0.00 deg
  calculated 0.42 deg). The last choice, 10.13 deg, sent `R = 26` and failed:
  the calculator has 25 steps.
- **Fix:** the web application sends `R` = 1-based position of the selected value.
- **Check:** `webapp/tests/test_api.py::test_radius_index_is_sent_unchanged`;
  MATLAB tests accept `R = 25` and reject `R = 26`.
- **Note:** found in the source code; the deployed executable was not inspected.
  For the same selection the new results differ from the old site.

## `JsonFileIpc`: `%` and `\` corrupted the reply (F9)

File: `+ultrasat/+services/+common/JsonFileIpc.m` (shared by all SOC workers).

- **What:** the reply was written with `fprintf(fid, OutputText)`, so the JSON
  text was used as a format string.
- **Effect:** a message containing `%` or `\` (for example a Windows path) was
  truncated or altered, and the client could not parse the reply.
- **Fix:** `fprintf(fid, '%s', OutputText)`.
- **Check:** `tests/test_JsonFileIpc.m/testPercentAndBackslashInResponse`.
  With the old file it fails in `jsondecode`; with the new file it passes.
- **Other services:** replies without these characters are unchanged.

## `JsonFileIpc`: error when a processed request could not be moved (F10)

- **What:** `AlreadyProcessedFiles` started as `[]`, and a file name was
  assigned to one element: `AlreadyProcessedFiles(end+1) = FileName`.
- **Effect:** when moving the request failed, this line raised
  `MATLAB:subsassigndimmismatch`; the file was not remembered, and was processed
  again on every cycle.
- **Fix:** the property starts as `strings(1,0)`.
- **Check:** `tests/test_JsonFileIpc.m/testFileThatCannotBeMovedIsProcessedOnce`.
  With the old file it fails with the error above; with the new file it passes.

## SNR worker (rewritten)

| Finding | Before | Now |
|---|---|---|
| F2 | `result = 0` even when the calculation failed | `status: "error"` with a message, no result fields |
| F3 | `processRequest.m` duplicated `processSnrJson.m` | one `processRequest.m` |
| F4 | unknown operation called the non-existent `strcpy` | `unknown action` error |
| F5 | nested JSON, quotes escaped by hand | flat JSON |
| F6 | calculator loaded on every request | loaded once per process |
| - | internal errors, with server paths, returned to the user | general message; details only in the log |

## Web application (replaces the old FastAPI bridge)

| Finding | Before | Now |
|---|---|---|
| F7 | one calculation blocked all requests | asynchronous waiting |
| F8 | file names from the time in milliseconds | time plus random part |

## Found during the end-to-end test of the new code

Both were in the first version of the new bridge, before any deployment:

- It deleted the request file as soon as the reply appeared, before the worker had
  moved it to `processed/`, so the worker logged an error for most requests. The
  request is now deleted only when there is no reply (timeout, client gone).
- On Windows the reply file can be locked for a moment after it is renamed; one
  of 176 requests failed. Reading is now retried until the timeout.

The test worker now follows the order of the real one.
